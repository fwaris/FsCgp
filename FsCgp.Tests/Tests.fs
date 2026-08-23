namespace FsCgp.Tests

open System
open System.IO
open System.Threading
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun
open FsCgp.CgpSer
open Xunit

module private Fixtures =
    let primitives () : Func<float>[] =
        [| { Key = "add"
             F = (fun (xs: float[]) -> xs.[0] + xs.[1])
             Arity = 2
             Desc = "+" }
           { Key = "subtract"
             F = (fun (xs: float[]) -> xs.[0] - xs.[1])
             Arity = 2
             Desc = "-" }
           { Key = "multiply"
             F = (fun (xs: float[]) -> xs.[0] * xs.[1])
             Arity = 2
             Desc = "*" } |]

    let compile backLevel =
        { NumInputs = 1
          NumOutputs = 1
          NumNodes = 8
          BackLevel = backLevel
          FunctionTable = primitives ()
          Constants = Some(floatConsts 3 10.0) }
        |> CgpBase.compile

    let cases () =
        [| -2.0; -1.0; 0.0; 1.0; 2.0; 3.0 |]
        |> Array.map (fun input ->
            { Inputs = [| input |]
              Expected = [| input * input + 1.0 |] })

    let loss (expected: float[]) (prediction: float[]) =
        let difference = expected.[0] - prediction.[0]
        difference * difference

    let evaluator cspec = createEvaluator cspec loss

module CgpTests =
    [<Fact>]
    let ``optimized evaluator matches reference evaluator`` () =
        let cspec = Fixtures.compile None
        let rng = RandomSource 101

        for _ in 1..50 do
            let genome = randomGenome cspec rng
            let optimized = evaluator cspec genome

            for input in [| -2.0; -0.5; 0.0; 2.5 |] do
                let expected = evalGenome cspec genome [| input |]
                Assert.Equal<float[]>(expected, optimized [| input |])

    [<Fact>]
    let ``levels-back one only allows the previous computational node`` () =
        let cspec = Fixtures.compile (Some 1)
        let rng = RandomSource 102

        for _ in 1..30 do
            let genome = randomGenome cspec rng
            let genes = genomeGenes genome
            validateGenome cspec genome

            for nodeIndex in 1 .. cspec.Spec.NumNodes - 1 do
                let nodeId = cspec.Spec.NumInputs + nodeIndex
                let offset = genomeOffset cspec nodeId
                let functionId = genes.[offset]

                if not (isConstant cspec functionId) then
                    let primitive = cspec.FtbleWithConst.[functionId]

                    for inputIndex in 0 .. primitive.Arity - 1 do
                        let source = genes.[offset + 1 + inputIndex]
                        Assert.True(source = 0 || source = nodeId - 1, $"node {nodeId} referred to {source}")

    [<Fact>]
    let ``single active mutation changes an active locus`` () =
        let cspec = Fixtures.compile None
        let genome = randomGenome cspec (RandomSource 103)
        let activeGenes, activeConstants = genomeMaskAndConstants cspec genome
        let child = mutate (RandomSource 104) SingleActive cspec genome
        let parentGenes, childGenes = genomeGenes genome, genomeGenes child
        let parentConstants, childConstants = genomeConstants genome, genomeConstants child

        let structuralChange =
            activeGenes
            |> Array.mapi (fun index active -> active && parentGenes.[index] <> childGenes.[index])
            |> Array.exists id

        let constantChange =
            activeConstants
            |> Array.mapi (fun index active -> active && parentConstants.[index] <> childConstants.[index])
            |> Array.exists id

        Assert.True(structuralChange || constantChange)

    [<Fact>]
    let ``point mutation with zero rate leaves a genome unchanged`` () =
        let cspec = Fixtures.compile None
        let genome = randomGenome cspec (RandomSource 105)
        let child = mutate (RandomSource 106) (Point 0.0) cspec genome
        Assert.Equal<int[]>(genomeGenes genome, genomeGenes child)
        Assert.Equal<float[]>(genomeConstants genome, genomeConstants child)

    [<Fact>]
    let ``point mutation selects a different function and output allele`` () =
        let cspec = Fixtures.compile None
        let genome = randomGenome cspec (RandomSource 106)
        let child = mutate (RandomSource 107) (Point 1.0) cspec genome
        let parentGenes = genomeGenes genome
        let childGenes = genomeGenes child

        for nodeIndex in 0 .. cspec.Spec.NumNodes - 1 do
            let functionIndex = nodeIndex * cspec.NodeLen
            Assert.NotEqual(parentGenes.[functionIndex], childGenes.[functionIndex])

        for outputIndex in cspec.OutputOffset .. cspec.GenomeSize - 1 do
            Assert.NotEqual(parentGenes.[outputIndex], childGenes.[outputIndex])

    [<Fact>]
    let ``whole node mutation regenerates complete node blocks`` () =
        let cspec = Fixtures.compile None
        let genome = randomGenome cspec (RandomSource 108)
        let child = mutate (RandomSource 109) (WholeNode 1.0) cspec genome
        let parentGenes = genomeGenes genome
        let childGenes = genomeGenes child

        for nodeIndex in 0 .. cspec.Spec.NumNodes - 1 do
            let offset = nodeIndex * cspec.NodeLen
            let parentBlock = Array.sub parentGenes offset cspec.NodeLen
            let childBlock = Array.sub childGenes offset cspec.NodeLen
            Assert.False((parentBlock = childBlock), $"node {nodeIndex} was unchanged")

    [<Fact>]
    let ``node preserving crossovers produce valid genomes`` () =
        let cspec = Fixtures.compile None
        let first = randomGenome cspec (RandomSource 107)
        let second = randomGenome cspec (RandomSource 108)
        let onePoint = crossover (RandomSource 109) (NodeOnePoint 1.0) cspec first second
        let subgraphChild = crossover (RandomSource 110) (Subgraph 1.0) cspec first second
        validateGenome cspec onePoint
        validateGenome cspec subgraphChild

    [<Fact>]
    let ``lambda is total offspring count rather than offspring per parent`` () =
        let cspec = Fixtures.compile None

        let config: RunConfig<float> =
            { defaultRunConfig<float> 111 with
                Mu = 2
                Lambda = 3
                MaxGenerations = 2
                Mutation = Point 0.1
                MaxDegreeOfParallelism = 1 }

        let result =
            run cspec config (Fixtures.evaluator cspec) (Fixtures.cases ()) CancellationToken.None None

        Assert.Equal(8, result.Evaluations)

    [<Fact>]
    let ``dropout resamples and reevaluates parents before selection`` () =
        let cspec = Fixtures.compile None
        let reported = ResizeArray<GenerationStats>()

        let progress =
            { new IProgress<GenerationStats> with
                member _.Report(stats) = reported.Add stats }

        let config: RunConfig<float> =
            { defaultRunConfig<float> 112 with
                Mu = 2
                Lambda = 3
                MaxGenerations = 2
                Mutation = Point 0.1
                Dataset = Dropout(0.5, 1)
                MaxDegreeOfParallelism = 1 }

        let result =
            run cspec config (Fixtures.evaluator cspec) (Fixtures.cases ()) CancellationToken.None (Some progress)

        Assert.Equal(12, result.Evaluations)
        Assert.All(reported, fun stats -> Assert.Equal(3, stats.DatasetSize))

    [<Fact>]
    let ``seeded runs are identical with sequential and parallel evaluation`` () =
        let cspec = Fixtures.compile None

        let baseConfig: RunConfig<float> =
            { defaultRunConfig<float> 113 with
                Mu = 6
                Lambda = 8
                MaxGenerations = 10
                Mutation = SingleActive
                Crossover = NodeOnePoint 0.5 }

        let sequential =
            run
                cspec
                { baseConfig with
                    MaxDegreeOfParallelism = 1 }
                (Fixtures.evaluator cspec)
                (Fixtures.cases ())
                CancellationToken.None
                None

        let parallelRun =
            run
                cspec
                { baseConfig with
                    MaxDegreeOfParallelism = 4 }
                (Fixtures.evaluator cspec)
                (Fixtures.cases ())
                CancellationToken.None
                None

        Assert.Equal(sequential.Best.Loss, parallelRun.Best.Loss)
        Assert.Equal<int[]>(genomeGenes sequential.Best.Genome, genomeGenes parallelRun.Best.Genome)
        Assert.Equal<float[]>(genomeConstants sequential.Best.Genome, genomeConstants parallelRun.Best.Genome)

    [<Fact>]
    let ``genome checkpoints round trip with matching specification`` () =
        let cspec = Fixtures.compile None
        let genome = randomGenome cspec (RandomSource 114)
        use writer = new StringWriter()
        saveGenome writer cspec genome
        use reader = new StringReader(writer.ToString())
        let restored = loadGenome<float> reader cspec

        match restored with
        | Error message -> failwith message
        | Ok value ->
            Assert.Equal<int[]>(genomeGenes genome, genomeGenes value)
            Assert.Equal<float[]>(genomeConstants genome, genomeConstants value)

    [<Fact>]
    let ``checkpoint rejects an incompatible specification`` () =
        let cspec = Fixtures.compile None
        let genome = randomGenome cspec (RandomSource 115)
        use writer = new StringWriter()
        saveGenome writer cspec genome

        let incompatible =
            { cspec.Spec with
                NumNodes = cspec.Spec.NumNodes + 1 }
            |> compile

        use reader = new StringReader(writer.ToString())

        match loadGenome<float> reader incompatible with
        | Error _ -> ()
        | Ok _ -> failwith "An incompatible checkpoint should not load."

    [<Fact>]
    let ``full dataset checkpoint resume preserves the deterministic search trace`` () =
        let cspec = Fixtures.compile None

        let config: RunConfig<float> =
            { defaultRunConfig<float> 115 with
                Mu = 4
                Lambda = 6
                Mutation = SingleActive
                Crossover = NodeOnePoint 0.5
                MaxDegreeOfParallelism = 1
                MaxGenerations = 5 }

        let firstHalf =
            run cspec config (Fixtures.evaluator cspec) (Fixtures.cases ()) CancellationToken.None None

        let checkpoint = checkpointFromResult cspec firstHalf

        let resumed =
            run
                cspec
                { config with
                    MaxGenerations = 10
                    ResumeFrom = Some checkpoint }
                (Fixtures.evaluator cspec)
                (Fixtures.cases ())
                CancellationToken.None
                None

        let uninterrupted =
            run
                cspec
                { config with MaxGenerations = 10 }
                (Fixtures.evaluator cspec)
                (Fixtures.cases ())
                CancellationToken.None
                None

        Assert.Equal(uninterrupted.Best.Loss, resumed.Best.Loss)
        Assert.Equal<int[]>(genomeGenes uninterrupted.Best.Genome, genomeGenes resumed.Best.Genome)
        Assert.Equal<float[]>(genomeConstants uninterrupted.Best.Genome, genomeConstants resumed.Best.Genome)

module Program =
    [<EntryPoint>]
    let main _ = 0
