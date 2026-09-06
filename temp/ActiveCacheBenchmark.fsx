#r "../FsCgp/bin/Release/net10.0/FsCgp.dll"

open System
open System.Diagnostics
open System.Threading
open System.Text.Json
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun

// Bounded CPU-only synthetic benchmark. Build Release first; no market data or
// saved genomes are read. Random parents are optimized with the normal FsCgp run.
let spec =
    { NumInputs = 2
      NumOutputs = 2
      NumNodes = 72
      BackLevel = Some 36
      FunctionTable =
        [| { Key = "id"
             Arity = 1
             Desc = "identity"
             F = fun x -> x.[0] }
           { Key = "add"
             Arity = 2
             Desc = "add"
             F = fun x -> x.[0] + x.[1] }
           { Key = "tanh"
             Arity = 1
             Desc = "tanh"
             F = fun x -> Math.Tanh x.[0] } |]
      Constants = Some(floatConsts 8 2.0) }
    |> compile

let cases =
    Array.init 2048 (fun i ->
        let x = float i / 1024.0 - 1.0

        { Inputs = [| x; x * x |]
          Expected = [| Math.Tanh(x + x * x); x |] })

let dataHash = ActiveGraph.datasetFingerprint StableValueCodec.float64 cases

let evaluator =
    createEvaluator spec (fun expected actual -> Array.map2 (fun a b -> (a - b) ** 2.0) expected actual |> Array.sum)

let timed action =
    let watch = Stopwatch.StartNew()
    let result = action ()
    watch.Stop()
    result, watch.Elapsed.TotalMilliseconds

let cache () =
    EvaluationCache.createFloat 20_000 "synthetic-float-primitives-mse-v1" (fun _ -> dataHash) spec evaluator

// Force the same active two-output graph while retaining independent inactive DNA.
let repeatGenomes =
    Array.init 1000 (fun i ->
        let original = randomGenome spec (RandomSource(123 + i))
        let dna = genomeGenes original
        dna.[0] <- 2 // constant is function zero, id one, add two
        dna.[1] <- 0
        dna.[2] <- 1
        dna.[spec.OutputOffset] <- spec.Spec.NumInputs
        dna.[spec.OutputOffset + 1] <- 0

        match tryCreateGenome spec dna (genomeConstants original) with
        | Ok value -> value
        | Error message -> failwith message)

let repeatedPlain, repeatedPlainMs =
    timed (fun () -> repeatGenomes |> Array.map (evaluator cases))

let repeatedCache = cache ()

let repeatedMemoized, repeatedCacheMs =
    timed (fun () -> repeatGenomes |> Array.map (repeatedCache.Evaluator cases))

if repeatedPlain <> repeatedMemoized then
    failwith "Repeated active-graph scores diverged."

let configuration: RunConfig<float> =
    { defaultRunConfig 14221 with
        Mu = 12
        Lambda = 48
        MaxGenerations = 24
        MaxDegreeOfParallelism = 4
        Mutation = SingleActive
        Crossover = Subgraph 0.45 }

let plain, plainMs =
    timed (fun () -> run spec configuration evaluator cases CancellationToken.None None)

let evolutionaryCache = cache ()

let memoized, cacheMs =
    timed (fun () -> run spec configuration evolutionaryCache.Evaluator cases CancellationToken.None None)

if
    plain.Best.Loss <> memoized.Best.Loss
    || genomeGenes plain.Best.Genome <> genomeGenes memoized.Best.Genome
    || genomeConstants plain.Best.Genome <> genomeConstants memoized.Best.Genome
    || plain.RandomState <> memoized.RandomState
then
    failwith "Cached and uncached evolution diverged."

printfn
    "%s"
    (JsonSerializer.Serialize
        {| repeated =
            {| submitted = repeatGenomes.Length
               plainMs = repeatedPlainMs
               cachedMs = repeatedCacheMs
               statistics = repeatedCache.Statistics |}
           evolution =
            {| submitted = plain.Evaluations
               plainMs = plainMs
               cachedMs = cacheMs
               statistics = evolutionaryCache.Statistics
               winnerLoss = plain.Best.Loss
               exactReplay = true |} |})
