namespace FsCgp

open System
open System.Threading.Tasks
open Avalonia
open Avalonia.Controls.ApplicationLifetimes
open Avalonia.FuncUI.Elmish
open Avalonia.FuncUI.Hosts
open Avalonia.Platform.Storage
open Avalonia.Styling
open Avalonia.Themes.Fluent
open Avalonia.Threading
open Elmish

type MainWindow() as this =
    inherit HostWindow()

    let runPickerOnUiThread (picker: unit -> Task<'result>) : Async<'result> =
        let completion = TaskCompletionSource<'result>()

        Dispatcher.UIThread.Post(
            Action(fun () ->
                Async.StartImmediate(
                    async {
                        try
                            let! result = picker () |> Async.AwaitTask
                            completion.TrySetResult result |> ignore
                        with error ->
                            completion.TrySetException error |> ignore
                    }
                ))
        )

        completion.Task |> Async.AwaitTask

    let genomeFileType () =
        let fileType = FilePickerFileType("FsCgp saved genome")
        fileType.Patterns <- [ "*.json" ]
        fileType

    let loadGenome () =
        async {
            try
                let options =
                    FilePickerOpenOptions(Title = "Load a saved FsCgp genome", AllowMultiple = false)

                options.FileTypeFilter <- [ genomeFileType () ]

                let! files = runPickerOnUiThread (fun () -> this.StorageProvider.OpenFilePickerAsync options)

                match files |> Seq.tryHead with
                | None -> return Ok None
                | Some file ->
                    let path = file.Path.LocalPath

                    return
                        match CgpGraph.loadViewerGenome path with
                        | Ok document -> Ok(Some(path, document))
                        | Error message -> Error message
            with error ->
                return Error $"Could not load the saved genome: {error.Message}"
        }

    do
        base.Title <- "FsCgp Graph Viewer"
        base.Width <- 1200.0
        base.Height <- 760.0
        base.MinWidth <- 840.0
        base.MinHeight <- 560.0

        Elmish.Program.mkProgram CgpGraphView.init (CgpGraphView.update loadGenome) CgpGraphView.view
        |> Program.withHost this
        |> Program.runWithAvaloniaSyncDispatch ()

type App() =
    inherit Application()

    override this.Initialize() =
        this.Styles.Add(FluentTheme())
        this.RequestedThemeVariant <- ThemeVariant.Dark

    override this.OnFrameworkInitializationCompleted() =
        match this.ApplicationLifetime with
        | :? IClassicDesktopStyleApplicationLifetime as desktopLifetime -> desktopLifetime.MainWindow <- MainWindow()
        | _ -> ()

module Program =
    [<EntryPoint; STAThread>]
    let main (args: string[]) =
        AppBuilder.Configure<App>().UsePlatformDetect().StartWithClassicDesktopLifetime(args)
