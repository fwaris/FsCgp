namespace FsCgp

open System.IO
open Avalonia
open Avalonia.Controls
open Avalonia.Controls.Primitives
open Avalonia.Controls.Shapes
open Avalonia.FuncUI
open Avalonia.FuncUI.DSL
open Avalonia.FuncUI.Types
open Avalonia.Layout
open Avalonia.Media
open global.Elmish

module CgpGraphView =
    type GenomeLoader = unit -> Async<Result<(string * GraphDocument) option, string>>

    type State =
        { Seed: int
          Zoom: float
          LayoutStrategy: GraphLayoutStrategy
          Source: string
          Status: string option
          Document: GraphDocument }

    type Msg =
        | Regenerate
        | SetZoom of float
        | SetLayoutStrategy of GraphLayoutStrategy
        | LoadGenome
        | GenomeLoaded of Result<(string * GraphDocument) option, string>

    let init () =
        { Seed = 1
          Zoom = 1.0
          LayoutStrategy = Vertical
          Source = "Generated seed 1"
          Status = None
          Document = CgpGraph.exampleDocument 1 },
        Cmd.none

    let private clampZoom value = max 0.25 (min 3.0 value)

    let update (loadGenome: GenomeLoader) message state =
        match message with
        | Regenerate ->
            let nextSeed = state.Seed + 1

            { Seed = nextSeed
              Zoom = state.Zoom
              LayoutStrategy = state.LayoutStrategy
              Source = $"Generated seed {nextSeed}"
              Status = None
              Document = CgpGraph.exampleDocument nextSeed },
            Cmd.none
        | SetZoom zoom -> { state with Zoom = clampZoom zoom }, Cmd.none
        | SetLayoutStrategy strategy -> { state with LayoutStrategy = strategy }, Cmd.none
        | LoadGenome ->
            { state with
                Status = Some "Choose a saved genome JSON file..." },
            Cmd.OfAsync.either loadGenome () GenomeLoaded (fun error ->
                GenomeLoaded(Error $"Unable to open the genome picker: {error.Message}"))
        | GenomeLoaded result ->
            match result with
            | Ok None -> { state with Status = None }, Cmd.none
            | Ok(Some(path, document)) ->
                { state with
                    Source = Path.GetFileName path
                    Status = Some $"Loaded {path}"
                    Document = document },
                Cmd.none
            | Error message -> { state with Status = Some message }, Cmd.none

    let private layoutStrategyLabel =
        function
        | Vertical -> "Vertical"
        | Horizontal -> "Horizontal"

    let private palette =
        function
        | InputNode -> "#155E75", "#67E8F9"
        | FunctionNode -> "#312E81", "#C4B5FD"
        | ConstantNode -> "#3F3F46", "#E4E4E7"
        | OutputNode -> "#7C2D12", "#FDBA74"

    let private edgeViews layout zoom : IView[] =
        layout.Edges
        |> Array.collect (fun edge ->
            let curve =
                edge.Points
                |> Array.pairwise
                |> Array.map (fun ((startX, startY), (endX, endY)) ->
                    (Line.create
                        [ Line.startPoint (startX * zoom, startY * zoom)
                          Line.endPoint (endX * zoom, endY * zoom)
                          Line.stroke "#64748B"
                          Line.strokeThickness (max 0.75 (1.5 * zoom)) ]
                    :> IView))

            let arrow =
                edge.TargetArrow
                |> Option.map (fun target ->
                    let tipX, tipY = target.Tip
                    let leftX, leftY = target.Left
                    let rightX, rightY = target.Right

                    [| (Line.create
                           [ Line.startPoint (tipX * zoom, tipY * zoom)
                             Line.endPoint (leftX * zoom, leftY * zoom)
                             Line.stroke "#94A3B8"
                             Line.strokeThickness (max 1.0 (1.75 * zoom)) ]
                       :> IView)
                       (Line.create
                           [ Line.startPoint (tipX * zoom, tipY * zoom)
                             Line.endPoint (rightX * zoom, rightY * zoom)
                             Line.stroke "#94A3B8"
                             Line.strokeThickness (max 1.0 (1.75 * zoom)) ]
                       :> IView) |])
                |> Option.defaultValue [||]

            Array.append curve arrow)

    let private nodeView zoom positioned : IView =
        let background, foreground = palette positioned.Node.Kind

        (Border.create
            [ Canvas.left (positioned.X * zoom)
              Canvas.top (positioned.Y * zoom)
              Border.width (positioned.Width * zoom)
              Border.height (positioned.Height * zoom)
              Border.background background
              Border.borderBrush foreground
              Border.borderThickness 1.0
              Border.cornerRadius (CornerRadius(6.0 * zoom))
              Border.padding (Thickness(8.0 * zoom, 4.0 * zoom))
              Border.child (
                  TextBlock.create
                      [ TextBlock.text positioned.Node.Label
                        TextBlock.foreground foreground
                        TextBlock.textAlignment TextAlignment.Center
                        TextBlock.verticalAlignment VerticalAlignment.Center
                        TextBlock.horizontalAlignment HorizontalAlignment.Stretch
                        TextBlock.fontSize (max 8.0 (12.0 * zoom))
                        TextBlock.textWrapping TextWrapping.Wrap ]
              ) ]
        :> IView)

    let view state dispatch =
        let layout = CgpGraph.layoutWith state.LayoutStrategy state.Document

        let canvas =
            Canvas.create
                [ Canvas.width (layout.Width * state.Zoom)
                  Canvas.height (layout.Height * state.Zoom)
                  Canvas.background "#0F172A"
                  Canvas.children (
                      Array.append (edgeViews layout state.Zoom) (layout.Nodes |> Array.map (nodeView state.Zoom))
                      |> Array.toList
                  ) ]

        let zoomPercent = int (state.Zoom * 100.0)
        let statusText = state.Status |> Option.defaultValue ""

        let statusColor =
            if
                statusText.StartsWith "The genome does not match"
                || statusText.StartsWith "Could not"
            then
                "#FCA5A5"
            else
                "#A7F3D0"

        let zoomControls =
            StackPanel.create
                [ DockPanel.dock Dock.Right
                  StackPanel.orientation Orientation.Horizontal
                  StackPanel.spacing 8.0
                  StackPanel.children
                      [ Button.create
                            [ Button.content "-"
                              Button.onClick (fun _ -> dispatch (SetZoom(state.Zoom - 0.1))) ]
                        Slider.create
                            [ Slider.minimum 0.25
                              Slider.maximum 3.0
                              Slider.width 140.0
                              Slider.value state.Zoom
                              Slider.onValueChanged (fun value -> dispatch (SetZoom value)) ]
                        Button.create
                            [ Button.content "+"
                              Button.onClick (fun _ -> dispatch (SetZoom(state.Zoom + 0.1))) ]
                        Button.create
                            [ Button.content (string zoomPercent + "%")
                              Button.onClick (fun _ -> dispatch (SetZoom 1.0)) ]
                        Button.create
                            [ Button.content "Vertical"
                              Button.background (
                                  if state.LayoutStrategy = Vertical then
                                      "#1D4ED8"
                                  else
                                      "#334155"
                              )
                              Button.foreground "#F8FAFC"
                              Button.onClick (fun _ -> dispatch (SetLayoutStrategy Vertical)) ]
                        Button.create
                            [ Button.content "Horizontal"
                              Button.background (
                                  if state.LayoutStrategy = Horizontal then
                                      "#1D4ED8"
                                  else
                                      "#334155"
                              )
                              Button.foreground "#F8FAFC"
                              Button.onClick (fun _ -> dispatch (SetLayoutStrategy Horizontal)) ]
                        Button.create
                            [ Button.content "Load saved genome..."
                              Button.onClick (fun _ -> dispatch LoadGenome) ]
                        Button.create
                            [ Button.content "Regenerate graph"
                              Button.onClick (fun _ -> dispatch Regenerate) ] ] ]

        Border.create
            [ Border.background "#0B1120"
              Border.child (
                  Grid.create
                      [ Grid.rowDefinitions "Auto,*"
                        Grid.children
                            [ Border.create
                                  [ Grid.row 0
                                    Border.background "#111827"
                                    Border.borderBrush "#334155"
                                    Border.borderThickness (Thickness(0.0, 0.0, 0.0, 1.0))
                                    Border.padding (Thickness(16.0, 12.0))
                                    Border.child (
                                        DockPanel.create
                                            [ DockPanel.children
                                                  [ zoomControls
                                                    TextBlock.create
                                                        [ DockPanel.dock Dock.Right
                                                          TextBlock.text statusText
                                                          TextBlock.foreground statusColor
                                                          TextBlock.maxWidth 360.0
                                                          TextBlock.textTrimming TextTrimming.CharacterEllipsis
                                                          TextBlock.verticalAlignment VerticalAlignment.Center
                                                          TextBlock.margin (Thickness(0.0, 0.0, 16.0, 0.0)) ]
                                                    TextBlock.create
                                                        [ TextBlock.text
                                                              $"CGP graph viewer - {layoutStrategyLabel state.LayoutStrategy} - {state.Source}"
                                                          TextBlock.foreground "#E2E8F0"
                                                          TextBlock.fontSize 18.0
                                                          TextBlock.fontWeight FontWeight.SemiBold
                                                          TextBlock.verticalAlignment VerticalAlignment.Center ] ] ]
                                    ) ]
                              ScrollViewer.create
                                  [ Grid.row 1
                                    ScrollViewer.horizontalScrollBarVisibility ScrollBarVisibility.Auto
                                    ScrollViewer.verticalScrollBarVisibility ScrollBarVisibility.Auto
                                    ScrollViewer.allowAutoHide false
                                    ScrollViewer.content canvas ] ] ]
              ) ]
