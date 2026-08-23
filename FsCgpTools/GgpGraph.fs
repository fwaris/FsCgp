namespace FsCgp

open FsCgp.CgpBase
open Microsoft.Msagl.Core.Geometry
open Microsoft.Msagl.Core.Geometry.Curves
open Microsoft.Msagl.Core.Layout
open Microsoft.Msagl.Core.Routing
open Microsoft.Msagl.Layout.Layered
open Microsoft.Msagl.Miscellaneous

/// The visual role of a CGP graph vertex.
type GraphNodeKind =
    | InputNode
    | FunctionNode
    | ConstantNode
    | OutputNode

/// A graph vertex independent of any UI toolkit.
type GraphNode =
    { Id: string
      Label: string
      Kind: GraphNodeKind }

/// A directed edge from a source value to a consumer.
type GraphEdge = { Source: string; Target: string }

/// A complete, UI-independent graph document.
type GraphDocument =
    { Nodes: GraphNode[]
      Edges: GraphEdge[] }

/// The data-flow orientation used by the MSAGL layered layout.
type GraphLayoutStrategy =
    | Vertical
    | Horizontal

/// A vertex with its calculated canvas position and dimensions.
type PositionedGraphNode =
    { Node: GraphNode
      X: float
      Y: float
      Width: float
      Height: float }

/// A routed graph edge, sampled as canvas points for the Avalonia renderer.
type PositionedGraphEdge =
    { Edge: GraphEdge
      Points: (float * float)[]
      TargetArrow: GraphArrow option }

/// A target arrowhead in canvas coordinates.
and GraphArrow =
    { Tip: float * float
      Left: float * float
      Right: float * float }

/// Layout data consumed by the Avalonia view.
type GraphLayout =
    { Width: float
      Height: float
      Nodes: PositionedGraphNode[]
      Edges: PositionedGraphEdge[] }

module CgpGraph =
    let private nodeId =
        function
        | Fun call -> $"function-{call.Id}"
        | Input inputIndex -> $"input-{inputIndex}"
        | Out(outputIndex, _) -> $"output-{outputIndex}"
        | Const value -> $"constant-{string value}"

    let private toGraphNode (inputLabels: string[]) =
        function
        | Fun call ->
            { Id = $"function-{call.Id}"
              Label = call.Func.Desc
              Kind = FunctionNode }
        | Input inputIndex ->
            { Id = $"input-{inputIndex}"
              Label =
                if inputIndex < inputLabels.Length then
                    inputLabels.[inputIndex]
                else
                    $"input[{inputIndex}]"
              Kind = InputNode }
        | Out(outputIndex, _) ->
            { Id = $"output-{outputIndex}"
              Label = $"output[{outputIndex}]"
              Kind = OutputNode }
        | Const value ->
            { Id = $"constant-{string value}"
              Label = string value
              Kind = ConstantNode }

    let private addNode inputLabels node nodes =
        let graphNode = toGraphNode inputLabels node

        if Map.containsKey graphNode.Id nodes then
            nodes
        else
            Map.add graphNode.Id graphNode nodes

    /// Converts the active CGP call graph to a reusable graph document.
    let makeGraph<'a> (callGraph: Node<'a>[]) (inputLabels: string[]) : GraphDocument =
        let rec collect node (nodes, edges) =
            let targetId = nodeId node
            let nodes' = addNode inputLabels node nodes

            match node with
            | Fun call ->
                call.Refs
                |> Array.fold
                    (fun (currentNodes, currentEdges) source ->
                        let sourceNodes, sourceEdges = collect source (currentNodes, currentEdges)

                        sourceNodes,
                        { Source = nodeId source
                          Target = targetId }
                        :: sourceEdges)
                    (nodes', edges)
            | Out(_, source) ->
                let sourceNodes, sourceEdges = collect source (nodes', edges)

                sourceNodes,
                { Source = nodeId source
                  Target = targetId }
                :: sourceEdges
            | Input _
            | Const _ -> nodes', edges

        let nodes, edges =
            callGraph |> Array.fold (fun state node -> collect node state) (Map.empty, [])

        { Nodes = nodes |> Map.toArray |> Array.map snd
          Edges = edges |> List.distinct |> List.toArray }

    let private nodeWidth = 132.0
    let private nodeHeight = 44.0
    let private nodeCornerRadius = 6.0
    let private canvasMargin = 40.0

    let private layoutSettings strategy =
        let settings = SugiyamaLayoutSettings()

        settings.LayerSeparation <- 72.0
        settings.NodeSeparation <- 28.0
        settings.RandomSeedForOrdering <- 0
        settings.EdgeRoutingSettings.EdgeRoutingMode <- EdgeRoutingMode.SugiyamaSplines

        match strategy with
        | Vertical -> ()
        | Horizontal ->
            // MSAGL's standard layered layout is top-to-bottom. Rotate it to
            // produce a left-to-right data-flow graph.
            settings.Transformation <- PlaneTransformation(0.0, -1.0, 0.0, 1.0, 0.0, 0.0)

        settings

    let private sampleEdge (toCanvasPoint: Point -> float * float) (edge: Edge) =
        match edge.Curve with
        | null -> [| toCanvasPoint edge.Source.Center; toCanvasPoint edge.Target.Center |]
        | curve ->
            let segmentCount = curve.Length / 16.0 |> ceil |> int |> max 2 |> min 128

            [| for segment in 0..segmentCount do
                   let progress = float segment / float segmentCount
                   let parameter = curve.ParStart + (curve.ParEnd - curve.ParStart) * progress
                   yield toCanvasPoint curve.[parameter] |]

    let private targetArrow (toCanvasPoint: Point -> float * float) (edge: Edge) points =
        match edge.EdgeGeometry with
        | null -> None
        | geometry ->
            match geometry.TargetArrowhead, points with
            | null, _
            | _, [| _ |]
            | _, [||] -> None
            | arrowhead, _ ->
                let tipX, tipY = toCanvasPoint arrowhead.TipPosition
                let previousX, previousY = points.[points.Length - 2]
                let directionX = tipX - previousX
                let directionY = tipY - previousY
                let directionLength = sqrt (directionX * directionX + directionY * directionY)

                if directionLength < 0.001 then
                    None
                else
                    let unitX = directionX / directionLength
                    let unitY = directionY / directionLength
                    let arrowLength = max 8.0 arrowhead.Length
                    let halfWidth = max 4.0 (arrowhead.Width / 2.0)
                    let backX = tipX - unitX * arrowLength
                    let backY = tipY - unitY * arrowLength
                    let perpendicularX = -unitY
                    let perpendicularY = unitX

                    Some
                        { Tip = tipX, tipY
                          Left = backX + perpendicularX * halfWidth, backY + perpendicularY * halfWidth
                          Right = backX - perpendicularX * halfWidth, backY - perpendicularY * halfWidth }

    /// Lays out the graph with the requested MSAGL Sugiyama strategy and exposes
    /// its routed geometry in canvas coordinates for any frontend.
    let layoutWith (strategy: GraphLayoutStrategy) (document: GraphDocument) : GraphLayout =
        let geometryGraph = GeometryGraph()

        let positionedById =
            document.Nodes
            |> Array.map (fun node ->
                let boundary =
                    CurveFactory.CreateRectangleWithRoundedCorners(
                        nodeWidth,
                        nodeHeight,
                        nodeCornerRadius,
                        nodeCornerRadius,
                        Point(0.0, 0.0)
                    )

                let geometryNode = Node(boundary, node.Id)
                geometryGraph.Nodes.Add geometryNode
                node.Id, (node, geometryNode))
            |> Map.ofArray

        let geometryEdges =
            document.Edges
            |> Array.choose (fun edge ->
                match Map.tryFind edge.Source positionedById, Map.tryFind edge.Target positionedById with
                | Some(_, source), Some(_, target) ->
                    let geometryEdge = Edge(source, target)
                    let arrowhead = Arrowhead()
                    arrowhead.Length <- 10.0
                    arrowhead.Width <- 8.0

                    let edgeGeometry = EdgeGeometry()
                    edgeGeometry.TargetArrowhead <- arrowhead
                    geometryEdge.EdgeGeometry <- edgeGeometry
                    geometryGraph.Edges.Add geometryEdge
                    Some(edge, geometryEdge)
                | _ -> None)

        LayoutHelpers.CalculateLayout(geometryGraph, layoutSettings strategy, null)

        let graphBounds = geometryGraph.BoundingBox

        let toCanvasPoint (point: Point) =
            point.X - graphBounds.Left + canvasMargin, graphBounds.Top - point.Y + canvasMargin

        let positionedNodes =
            positionedById
            |> Map.toArray
            |> Array.map (fun (_, (node, geometryNode)) ->
                let bounds = geometryNode.BoundingBox

                { Node = node
                  X = bounds.Left - graphBounds.Left + canvasMargin
                  Y = graphBounds.Top - bounds.Top + canvasMargin
                  Width = bounds.Width
                  Height = bounds.Height })

        { Width = max 840.0 (graphBounds.Width + 2.0 * canvasMargin)
          Height = max 560.0 (graphBounds.Height + 2.0 * canvasMargin)
          Nodes = positionedNodes
          Edges =
            geometryEdges
            |> Array.map (fun (edge, geometryEdge) ->
                let points = sampleEdge toCanvasPoint geometryEdge

                { Edge = edge
                  Points = points
                  TargetArrow = targetArrow toCanvasPoint geometryEdge points }) }

    /// Lays out a graph with the default vertical, top-to-bottom strategy.
    let layout (document: GraphDocument) : GraphLayout = layoutWith Vertical document

    /// Creates the CGP specification supported by the standalone graph viewer.
    /// Saved genomes must use this exact topology and primitive table.
    let createViewerSpecification () =
        let binary key description (operation: float[] -> float) : Func<float> =
            { Key = key
              F = operation
              Arity = 2
              Desc = description }

        let primitives: Func<float>[] =
            [| binary "add" "+" (fun values -> values.[0] + values.[1])
               binary "subtract" "-" (fun values -> values.[0] - values.[1])
               binary "multiply" "*" (fun values -> values.[0] * values.[1]) |]

        { NumInputs = 1
          NumOutputs = 1
          NumNodes = 12
          BackLevel = None
          FunctionTable = primitives
          Constants = Some(floatConsts 2 10.0) }

    let private viewerCompiledSpecification = createViewerSpecification () |> compile
    let private viewerInputLabels = [| "x" |]

    let private documentFromGenome compiled genome =
        callGraph compiled genome |> fun graph -> makeGraph graph viewerInputLabels

    /// Loads a saved single-genome JSON document for the viewer's built-in specification.
    let loadViewerGenome path =
        try
            CgpSer.loadGenomeFrom<float> path viewerCompiledSpecification
            |> Result.map (documentFromGenome viewerCompiledSpecification)
            |> Result.mapError (fun message ->
                $"The genome does not match the viewer specification (1 input, 1 output, 12 nodes, +, -, *): {message}")
        with error ->
            Error $"Could not read the saved genome: {error.Message}"

    /// A seeded graph used by the standalone Avalonia tool.
    let exampleDocument seed =

        let rec findExpressedGraph candidate attempt =
            let genome = randomGenome viewerCompiledSpecification (RandomSource candidate)
            let graph = callGraph viewerCompiledSpecification genome

            let activeFunctionCount =
                graph
                |> Array.sumBy (function
                    | Fun _ -> 1
                    | _ -> 0)

            if activeFunctionCount >= 3 || attempt = 255 then
                graph
            else
                findExpressedGraph (candidate + 1) (attempt + 1)

        findExpressedGraph seed 0 |> fun graph -> makeGraph graph viewerInputLabels
