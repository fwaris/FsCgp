module Reference

open System
open System.IO
open System.Diagnostics
open System.Threading
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun
open FsCgp.CgpSer

let primitive key f : Func<float> =
    {
        Key = key
        Desc = key
        Arity = 2
        F = fun xs -> f xs.[0] xs.[1]
    }

let spec =
    compile
        {
            NumInputs = 2
            NumOutputs = 2
            NumNodes = 24
            BackLevel = Some 8
            Constants = Some(floatConsts 3 10.)
            FunctionTable = [| primitive "add" (+); primitive "sub" (-); primitive "mul" (*) |]
        }

let cases =
    Array.init 256 (fun i ->
        let x = float (i % 31 - 15) / 16. in
        let y = float (i % 13 - 6) / 8. in

        {
            Inputs = [| x; y |]
            Expected = [| x * x + y; x - y |]
        })

let score =
    createEvaluator spec (fun y p ->
        let a = y.[0] - p.[0] in
        let b = y.[1] - p.[1] in
        a * a + b * b)

let config mode workers generations =
    { defaultRunConfig 731 with
        Mu = 6
        Lambda = 16
        RandomImmigrants = 2
        MaxGenerations = generations
        MaxDegreeOfParallelism = workers
        Mutation =
            (match mode with
             | 0 -> SingleActive
             | 1 -> Point 0.07
             | _ -> WholeNode 0.12)
        Crossover =
            (match mode with
             | 0 -> MutationOnly
             | 1 -> Subgraph 0.7
             | _ -> NodeOnePoint 0.6)
        Dataset = (if mode = 2 then Dropout(0.4, 3) else FullDataset)
        Replacement = (if mode = 2 then MuCommaLambda else MuPlusLambda)
        Selection = (if mode = 1 then ParetoLossAndComplexity else LossOnly)
    }

let runOne cfg =
    run spec cfg score cases CancellationToken.None None

[<EntryPoint>]
let main args =
    let root = args.[0]
    Directory.CreateDirectory root |> ignore
    let path name = Path.Combine(root, name)

    if args.[1] = "resume" then
        let c =
            loadCheckpointFrom<float> (path "rust-half.json") spec
            |> Result.defaultWith failwith

        let resumed =
            runOne
                { (config 1 4 30) with
                    ResumeFrom = Some c
                }

        saveCheckpointTo (path "fsharp-resumed.json") spec (checkpointFromResult spec resumed)

        let hop name generation =
            let input =
                loadCheckpointFrom<float> (path name) spec |> Result.defaultWith failwith

            runOne
                { (config 1 4 generation) with
                    ResumeFrom = Some input
                }
            |> checkpointFromResult spec

        saveCheckpointTo (path "fsharp-from-rust-hop.json") spec (hop "rust-hop.json" 30)
        saveCheckpointTo (path "fsharp-hop.json") spec (hop "rust-half.json" 20)
    elif args.[1] = "bench" then
        let w = int args.[2]
        let repeat = int args.[3]
        let cfg = config 1 w 60

        for _ in 1..12 do
            runOne cfg |> ignore

        let clock = Stopwatch.StartNew()

        for _ in 1..repeat do
            runOne cfg |> ignore

        printfn "%.6f" clock.Elapsed.TotalMilliseconds
    else
        let rng = RandomSource -199

        let probes =
            [|
                for i in 0..119 do
                    let left = randomGenome spec rng
                    let right = randomGenome spec rng
                    let cfg = config (i % 3) 1 1
                    let crossed = crossover rng cfg.Crossover spec left right
                    let child = mutate rng cfg.Mutation spec crossed
                    let mask, constantMask = genomeMaskAndConstants spec child
                    let row = cases.[i].Inputs

                    yield
                        {|
                            genes = genomeGenes child
                            constants = genomeConstants child
                            mask = mask
                            constantMask = constantMask
                            outputs = evalGenome spec child row
                            state = rng.State
                        |}
            |]

        File.WriteAllText(path "operators.json", System.Text.Json.JsonSerializer.Serialize probes)
        // Every prefix tests the entire ordered population and saved RNG state.
        for mode in 0..2 do
            for gen in 1..30 do
                let cfg = config mode 1 gen
                let result = runOne cfg
                saveCheckpointTo (path (sprintf "fsharp-%d-%02d.json" mode gen)) spec (checkpointFromResult spec result)

    0
