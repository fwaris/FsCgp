// Build FsCgpTools in Release mode before running this script.
#r "../FsCgp/bin/Release/net10.0/FsCgp.dll"
#r "bin/Release/net10.0/FsCgpTools.dll"

open System
open System.IO
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpSer

let document = CgpGraph.exampleDocument 42
let layout = CgpGraph.layout document
let horizontalLayout = CgpGraph.layoutWith Horizontal document

let assertLayout name candidate =
    if candidate.Edges.Length <> document.Edges.Length then
        failwith $"MSAGL did not lay out every graph edge for the {name} strategy."

    if candidate.Edges |> Array.exists (fun edge -> edge.Points.Length < 2) then
        failwith $"MSAGL did not produce renderable geometry for every {name} edge."

    if candidate.Edges |> Array.exists (fun edge -> edge.TargetArrow.IsNone) then
        failwith $"MSAGL did not produce a target arrowhead for every {name} edge."

assertLayout "vertical" layout
assertLayout "horizontal" horizontalLayout

let savedGenomePath =
    Path.Combine(Path.GetTempPath(), $"fscgp-viewer-{Guid.NewGuid():N}.json")

let viewerCompiled = CgpGraph.createViewerSpecification () |> compile
let savedGenome = randomGenome viewerCompiled (RandomSource 42)

try
    saveGenomeTo savedGenomePath viewerCompiled savedGenome

    match CgpGraph.loadViewerGenome savedGenomePath with
    | Error message -> failwith message
    | Ok loadedDocument ->
        let expectedDocument =
            callGraph viewerCompiled savedGenome
            |> fun graph -> CgpGraph.makeGraph graph [| "x" |]

        if loadedDocument.Nodes.Length <> expectedDocument.Nodes.Length then
            failwith "The viewer did not reconstruct the expected loaded genome graph."
finally
    File.Delete savedGenomePath

printfn "Graph contains %d nodes and %d edges." document.Nodes.Length document.Edges.Length
printfn "Vertical MSAGL Sugiyama canvas: %.0f x %.0f" layout.Width layout.Height
printfn "Horizontal MSAGL Sugiyama canvas: %.0f x %.0f" horizontalLayout.Width horizontalLayout.Height
printfn "Routed curve samples: %d" (layout.Edges |> Array.sumBy (fun edge -> edge.Points.Length))
printfn "Saved genome load: passed"
