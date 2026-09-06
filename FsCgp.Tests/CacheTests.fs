namespace FsCgp.Tests

open System
open System.Globalization
open System.IO
open System.Threading
open System.Threading.Tasks
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun
open Xunit

module private CacheFixtures =
    let spec: CompiledSpec<float> =
        { NumInputs = 2
          NumOutputs = 2
          NumNodes = 8
          BackLevel = None
          FunctionTable =
            [| { Key = "id"
                 F = (fun x -> x.[0])
                 Arity = 1
                 Desc = "identity" }
               { Key = "add"
                 F = (fun x -> x.[0] + x.[1])
                 Arity = 2
                 Desc = "add" }
               { Key = "sub"
                 F = (fun x -> x.[0] - x.[1])
                 Arity = 2
                 Desc = "subtract" }
               { Key = "tanh"
                 F = (fun x -> Math.Tanh x.[0])
                 Arity = 1
                 Desc = "tanh" } |]
          Constants = Some(floatConsts 3 2.0) }
        |> compile

    let genome nodes outputs constants =
        let genes = Array.zeroCreate spec.GenomeSize

        for node in 0 .. spec.Spec.NumNodes - 1 do
            genes.[node * spec.NodeLen] <- 1

        for node, functionId, arguments in nodes do
            let offset = node * spec.NodeLen
            genes.[offset] <- functionId
            arguments |> List.iteri (fun i source -> genes.[offset + i + 1] <- source)

        outputs |> List.iteri (fun i source -> genes.[spec.OutputOffset + i] <- source)

        match tryCreateGenome spec genes constants with
        | Ok genome -> genome
        | Error error -> failwith error

    let simple = genome [ 0, 2, [ 0; 1 ] ] [ 2; 0 ] [| 1.0; 2.0; 3.0 |]
    let fingerprint = ActiveGraph.fingerprint StableValueCodec.float64 spec
    let dataKey = ActiveGraph.datasetFingerprint StableValueCodec.float64

    let cases =
        [| for value in -3.0 .. 1.0..3.0 ->
               { Inputs = [| value; 0.25 |]
                 Expected = [| value + 0.25; value |] } |]

    let evaluate =
        createEvaluator spec (fun expected actual ->
            Array.map2 (fun a b -> (a - b) ** 2.0) expected actual |> Array.sum)

    let cached capacity evaluate =
        EvaluationCache.createFloat capacity "fixture-evaluator-v1" dataKey spec evaluate

    let assertRunEqual (left: RunResult<float>) (right: RunResult<float>) =
        Assert.Equal(left.Status, right.Status)
        Assert.Equal(left.Generations, right.Generations)
        Assert.Equal(left.RandomState, right.RandomState)
        Assert.Equal(left.Population.Length, right.Population.Length)

        Array.iter2
            (fun (a: Individual<float>) (b: Individual<float>) ->
                Assert.Equal(a.Loss, b.Loss)
                Assert.Equal(a.Complexity, b.Complexity)
                Assert.Equal<int[]>(genomeGenes a.Genome, genomeGenes b.Genome)
                Assert.Equal<float[]>(genomeConstants a.Genome, genomeConstants b.Genome))
            left.Population
            right.Population

module ActiveGraphCacheTests =
    open CacheFixtures

    [<Fact>]
    let ``inactive nodes constants and spare operands do not change the key`` () =
        let first = genome [ 0, 1, [ 0; 0 ] ] [ 2; 0 ] [| 1.0; 2.0; 3.0 |]
        let other = genome [ 0, 1, [ 0; 1 ]; 7, 3, [ 1; 0 ] ] [ 2; 0 ] [| -1.0; 9.0; 8.0 |]
        Assert.Equal(fingerprint first, fingerprint other)

    [<Fact>]
    let ``active graph relocation keeps identity but inputs and output order matter`` () =
        let relocated = genome [ 5, 2, [ 0; 1 ] ] [ 7; 0 ] [| 1.0; 2.0; 3.0 |]
        let inputsChanged = genome [ 0, 2, [ 1; 1 ] ] [ 2; 0 ] [| 1.0; 2.0; 3.0 |]
        let outputsChanged = genome [ 0, 2, [ 0; 1 ] ] [ 0; 2 ] [| 1.0; 2.0; 3.0 |]
        Assert.Equal(fingerprint simple, fingerprint relocated)
        Assert.NotEqual<string>(fingerprint simple, fingerprint inputsChanged)
        Assert.NotEqual<string>(fingerprint simple, fingerprint outputsChanged)

    [<Fact>]
    let ``sharing is preserved even when duplicated subgraphs compute identical values`` () =
        let shared = genome [ 0, 2, [ 0; 1 ]; 2, 2, [ 2; 2 ] ] [ 4; 0 ] [| 1.0; 2.0; 3.0 |]

        let copied =
            genome [ 0, 2, [ 0; 1 ]; 1, 2, [ 0; 1 ]; 2, 2, [ 2; 3 ] ] [ 4; 0 ] [| 1.0; 2.0; 3.0 |]

        Assert.Equal<float[]>(evalGenome spec shared [| 1.0; 2.0 |], evalGenome spec copied [| 1.0; 2.0 |])
        Assert.NotEqual<string>(fingerprint shared, fingerprint copied)

    [<Fact>]
    let ``constant slot labels are ignored but used constant bits are exact`` () =
        let first = genome [ 0, 0, [ 0 ] ] [ 2; 0 ] [| 0.0; 2.0; 3.0 |]
        let same = genome [ 0, 0, [ 2 ] ] [ 2; 0 ] [| 2.0; 9.0; 0.0 |]

        let negativeZero =
            genome [ 0, 0, [ 0 ] ] [ 2; 0 ] [| BitConverter.Int64BitsToDouble Int64.MinValue; 2.0; 3.0 |]

        Assert.Equal(fingerprint first, fingerprint same)
        Assert.NotEqual<string>(fingerprint first, fingerprint negativeZero)
        let originalCulture = CultureInfo.CurrentCulture

        try
            let before = fingerprint same
            CultureInfo.CurrentCulture <- CultureInfo.GetCultureInfo "fr-FR"
            Assert.Equal(before, fingerprint same)
        finally
            CultureInfo.CurrentCulture <- originalCulture

    [<Fact>]
    let ``function identities and every output are included without algebraic rewriting`` () =
        let minus = genome [ 0, 3, [ 0; 1 ] ] [ 2; 0 ] [| 1.0; 2.0; 3.0 |]
        let reverse = genome [ 0, 2, [ 1; 0 ] ] [ 2; 0 ] [| 1.0; 2.0; 3.0 |]
        let secondOutput = genome [ 0, 2, [ 0; 1 ] ] [ 2; 1 ] [| 1.0; 2.0; 3.0 |]
        Assert.NotEqual<string>(fingerprint simple, fingerprint minus)
        Assert.NotEqual<string>(fingerprint simple, fingerprint reverse)
        Assert.NotEqual<string>(fingerprint simple, fingerprint secondOutput)

    [<Fact>]
    let ``cache coalesces concurrent duplicates without sharing mutable evaluators`` () =
        use started = new ManualResetEventSlim(false)
        use release = new ManualResetEventSlim(false)

        let cache =
            cached 8 (fun data genome ->
                started.Set()
                Assert.True(release.Wait(TimeSpan.FromSeconds 10.0))
                evaluate data genome)

        let work = Array.init 8 (fun _ -> Task.Run(fun () -> cache.Evaluator cases simple))
        Assert.True(started.Wait(TimeSpan.FromSeconds 10.0))
        release.Set()
        Task.WaitAll(work |> Array.map (fun task -> task :> Task))
        Assert.All(work, fun task -> Assert.Equal(0.0, task.Result))
        Assert.Equal(1L, cache.Statistics.EvaluatorCalls)
        Assert.Equal(7L, cache.Statistics.Hits)
        Assert.Equal(1, cache.Statistics.Count)
        Assert.Equal(0, cache.Statistics.InFlight)

    [<Fact>]
    let ``data changes and sample changes cannot reuse old fitness`` () =
        let cache = cached 8 evaluate
        cache.Evaluator cases simple |> ignore

        let altered =
            cases
            |> Array.map (fun row ->
                { row with
                    Expected = Array.map ((+) 2.0) row.Expected })

        Assert.NotEqual(cache.Evaluator cases simple, cache.Evaluator altered simple)
        cache.Evaluator cases.[0..2] simple |> ignore
        Assert.Equal(3L, cache.Statistics.EvaluatorCalls)

    [<Fact>]
    let ``failures and nonfinite fitness are never persisted`` () =
        let mutable calls = 0

        let cache =
            cached 4 (fun _ _ ->
                calls <- calls + 1

                if calls = 1 then failwith "fixture fault"
                elif calls = 2 then Double.NaN
                else 3.0)

        Assert.ThrowsAny<Exception>(fun () -> cache.Evaluator cases simple |> ignore)
        |> ignore

        Assert.ThrowsAny<Exception>(fun () -> cache.Evaluator cases simple |> ignore)
        |> ignore

        Assert.Equal(0, cache.Statistics.Count)
        Assert.Equal(3.0, cache.Evaluator cases simple)
        Assert.Equal(3.0, cache.Evaluator cases simple)
        Assert.Equal(3L, cache.Statistics.EvaluatorCalls)
        Assert.Equal(2L, cache.Statistics.Failures)

    [<Fact>]
    let ``bounded cache evicts old keys and snapshot restore verifies context and content`` () =
        let cache = cached 2 evaluate
        let other = genome [] [ 0; 1 ] [| 1.0; 2.0; 3.0 |]
        let third = genome [] [ 1; 0 ] [| 1.0; 2.0; 3.0 |]
        cache.Evaluator cases simple |> ignore
        cache.Evaluator cases other |> ignore
        cache.Evaluator cases third |> ignore
        Assert.Equal(2, cache.Statistics.Count)
        Assert.Equal(1L, cache.Statistics.Evictions)
        let snapshot = cache.Snapshot()
        use writer = new StringWriter()
        EvaluationCache.saveSnapshot writer snapshot
        use reader = new StringReader(writer.ToString())

        let restoredSnapshot =
            match EvaluationCache.loadSnapshot reader with
            | Ok value -> value
            | Error error -> failwith error

        let restored = cached 2 (fun _ _ -> failwith "Restored entry should be a hit.")
        Assert.Equal(Ok(), restored.Restore restoredSnapshot)
        Assert.Equal(cache.Evaluator cases third, restored.Evaluator cases third)
        Assert.Equal(0L, restored.Statistics.EvaluatorCalls)

        let wrongContext =
            EvaluationCache.createFloat 2 "changed-primitives-or-fitness" dataKey spec evaluate

        Assert.True(Result.isError (wrongContext.Restore snapshot))
        Assert.True(Result.isError ((cached 1 evaluate).Restore snapshot))

        let corrupted =
            { snapshot with
                Entries =
                    Array.map
                        (fun entry ->
                            { entry with
                                Fitness = entry.Fitness + 1.0 })
                        snapshot.Entries }

        Assert.True(Result.isError ((cached 2 evaluate).Restore corrupted))
        Assert.True(Result.isError ((cached 2 evaluate).Restore { snapshot with SchemaVersion = 99 }))

    [<Fact>]
    let ``cached parallel and uncached evolution preserve every submitted genome and random state`` () =
        let configuration: RunConfig<float> =
            { defaultRunConfig 7739 with
                Mu = 8
                Lambda = 24
                MaxGenerations = 20
                Mutation = WholeNode 0.05
                Crossover = Subgraph 0.45
                MaxDegreeOfParallelism = 4 }

        let plain = run spec configuration evaluate cases CancellationToken.None None
        let cache = cached 512 evaluate

        let memoized =
            run spec configuration cache.Evaluator cases CancellationToken.None None

        assertRunEqual plain memoized
        Assert.Equal(plain.Evaluations, memoized.Evaluations)
        Assert.True(cache.Statistics.Hits > 0L)
        Assert.True(cache.Statistics.EvaluatorCalls < int64 memoized.Evaluations)

        let sequential =
            run
                spec
                { configuration with
                    MaxDegreeOfParallelism = 1 }
                (cached 512 evaluate).Evaluator
                cases
                CancellationToken.None
                None

        assertRunEqual plain sequential

    [<Fact>]
    let ``dropout cached search matches uncached search`` () =
        let configuration: RunConfig<float> =
            { defaultRunConfig 8841 with
                Mu = 6
                Lambda = 16
                MaxGenerations = 8
                Mutation = SingleActive
                Dataset = Dropout(0.6, 2)
                MaxDegreeOfParallelism = 4 }

        let plain = run spec configuration evaluate cases CancellationToken.None None

        let memoized =
            run spec configuration (cached 512 evaluate).Evaluator cases CancellationToken.None None

        assertRunEqual plain memoized
        Assert.Equal(plain.Evaluations, memoized.Evaluations)

    [<Fact>]
    let ``warm and cold cache checkpoint recovery match uninterrupted optimization`` () =
        let configuration: RunConfig<float> =
            { defaultRunConfig 9182 with
                Mu = 8
                Lambda = 16
                MaxGenerations = 16
                Mutation = SingleActive
                Crossover = Subgraph 0.45
                MaxDegreeOfParallelism = 4 }

        let complete = run spec configuration evaluate cases CancellationToken.None None
        let cache = cached 512 evaluate

        let first =
            run
                spec
                { configuration with
                    MaxGenerations = 8 }
                cache.Evaluator
                cases
                CancellationToken.None
                None

        let checkpoint = CgpSer.checkpointFromResult spec first
        let restored = cached 512 evaluate
        Assert.Equal(Ok(), restored.Restore(cache.Snapshot()))

        let resume =
            { configuration with
                ResumeFrom = Some checkpoint }

        let warm = run spec resume restored.Evaluator cases CancellationToken.None None

        let cold =
            run spec resume (cached 512 evaluate).Evaluator cases CancellationToken.None None

        assertRunEqual complete warm
        assertRunEqual complete cold
        Assert.Equal(complete.Evaluations, first.Evaluations + warm.Evaluations)
