namespace FsCgp

open System
open System.Threading
open System.Threading.Tasks
open FsCgp.CgpBase

type TestCase<'a> = { Inputs: 'a[]; Expected: 'a[] }

/// The first argument is the expected value; the second is the prediction.
type Loss<'a> = 'a[] -> 'a[] -> float
type Evaluator<'a> = TestCase<'a>[] -> Genome<'a> -> float

type DatasetPolicy =
    | FullDataset
    | Dropout of fraction: float * resampleEvery: int

type ReplacementStrategy =
    | MuPlusLambda
    | MuCommaLambda

type FitnessSelection =
    | LossOnly
    | ParetoLossAndComplexity

type RunStatus =
    | Completed
    | Cancelled
    | Terminated

type Individual<'a> =
    { Genome: Genome<'a>
      Loss: float
      Complexity: int }

type GenerationStats =
    { Generation: int
      Evaluations: int
      DatasetSize: int
      BestLoss: float
      BestComplexity: int
      MedianLoss: float }

type RunConfig<'a> =
    { Mu: int
      Lambda: int
      RandomImmigrants: int
      Replacement: ReplacementStrategy
      Mutation: MutationPolicy
      Crossover: CrossoverPolicy
      Dataset: DatasetPolicy
      Selection: FitnessSelection
      Seed: int
      MaxDegreeOfParallelism: int
      MaxGenerations: int
      InitialGenome: Genome<'a> option
      ResumeFrom: RunCheckpoint<'a> option
      TerminateWhen: (GenerationStats -> bool) option }

and RunCheckpoint<'a> =
    { SchemaVersion: int
      SpecFingerprint: string
      Generation: int
      RandomState: uint64
      Population: Individual<'a>[] }

type RunResult<'a> =
    { Status: RunStatus
      Generations: int
      Evaluations: int
      RandomState: uint64
      Best: Individual<'a>
      Population: Individual<'a>[] }

module CgpRun =
    let defaultRunConfig<'a> (seed: int) : RunConfig<'a> =
        { Mu = 1
          Lambda = 4
          RandomImmigrants = 0
          Replacement = MuPlusLambda
          Mutation = SingleActive
          Crossover = MutationOnly
          Dataset = FullDataset
          Selection = LossOnly
          Seed = seed
          MaxDegreeOfParallelism = max 1 Environment.ProcessorCount
          MaxGenerations = 10_000
          InitialGenome = None
          ResumeFrom = None
          TerminateWhen = None }

    let private finiteLoss value =
        if Double.IsNaN value || Double.IsInfinity value then
            Double.MaxValue
        else
            value

    /// Builds a deterministic evaluator. Parallelism is intentionally handled
    /// across individuals by run, never nested across test cases.
    let createEvaluator (cspec: CompiledSpec<'a>) (loss: Loss<'a>) : Evaluator<'a> =
        fun testCases genome ->
            if isNull testCases || testCases.Length = 0 then
                invalidArg (nameof testCases) "At least one test case is required."

            let evaluate = evaluator cspec genome
            let mutable sum = 0.0

            for testCase in testCases do
                if isNull testCase.Inputs || isNull testCase.Expected then
                    invalidArg (nameof testCases) "Test cases cannot contain null vectors."

                let prediction = evaluate testCase.Inputs
                sum <- sum + finiteLoss (loss testCase.Expected prediction)

            finiteLoss (sum / float testCases.Length)

    let private complexity cspec genome =
        activeGenes cspec genome |> Array.sumBy (fun active -> if active then 1 else 0)

    let private evaluateGenomes config cspec evaluator testCases (genomes: Genome<'a>[]) =
        let evaluated = Array.zeroCreate<Individual<'a>> genomes.Length

        let evaluateOne index =
            let genome = genomes.[index]

            evaluated.[index] <-
                { Genome = genome
                  Loss = evaluator testCases genome
                  Complexity = complexity cspec genome }

        if config.MaxDegreeOfParallelism = 1 || genomes.Length <= 1 then
            for index in 0 .. genomes.Length - 1 do
                evaluateOne index
        else
            let options =
                ParallelOptions(MaxDegreeOfParallelism = config.MaxDegreeOfParallelism)

            Parallel.For(0, genomes.Length, options, Action<int>(evaluateOne)) |> ignore

        evaluated

    let private dominates left right =
        (left.Loss <= right.Loss && left.Complexity <= right.Complexity)
        && (left.Loss < right.Loss || left.Complexity < right.Complexity)

    let private firstParetoFront (individuals: Individual<'a>[]) =
        individuals
        |> Array.filter (fun candidate -> individuals |> Array.exists (fun other -> dominates other candidate) |> not)

    let private selectPopulation count selection (candidates: (Individual<'a> * int)[]) =
        if candidates.Length < count then
            invalidArg (nameof candidates) "There are too few candidates to select the next population."

        match selection with
        | LossOnly ->
            candidates
            |> Array.sortBy (fun (individual, priority) -> individual.Loss, priority, individual.Complexity)
            |> Array.take count
            |> Array.map fst
        | ParetoLossAndComplexity ->
            let rec select (remaining: (Individual<'a> * int)[]) (selected: (Individual<'a> * int)[]) =
                if selected.Length >= count then
                    selected
                else
                    let front = firstParetoFront (remaining |> Array.map fst)

                    let isInFront individual =
                        front
                        |> Array.exists (fun frontIndividual -> Object.ReferenceEquals(frontIndividual, individual))

                    let taggedFront = remaining |> Array.filter (fun (item, _) -> isInFront item)

                    let orderedFront =
                        taggedFront
                        |> Array.sortBy (fun (item, priority) -> item.Loss, item.Complexity, priority)

                    let available = count - selected.Length
                    let chosen = orderedFront |> Array.truncate available

                    let remaining' = remaining |> Array.filter (fun (item, _) -> isInFront item |> not)

                    select remaining' (Array.append selected chosen)

            select candidates [||] |> Array.map fst

    let private medianLoss (population: Individual<'a>[]) =
        let ordered =
            population |> Array.map (fun individual -> individual.Loss) |> Array.sort

        let midpoint = ordered.Length / 2

        if ordered.Length % 2 = 1 then
            ordered.[midpoint]
        else
            (ordered.[midpoint - 1] + ordered.[midpoint]) / 2.0

    let private selectParent (rng: RandomSource) (parents: Individual<'a>[]) = parents.[rng.NextInt parents.Length]

    let private breed config cspec (rng: RandomSource) (parents: Individual<'a>[]) =
        Array.init config.Lambda (fun _ ->
            let left = selectParent rng parents

            let right =
                if parents.Length = 1 then
                    left
                else
                    let mutable candidate = selectParent rng parents

                    while obj.ReferenceEquals(candidate.Genome.Genes, left.Genome.Genes) do
                        candidate <- selectParent rng parents

                    candidate

            let child = crossover rng config.Crossover cspec left.Genome right.Genome
            mutate rng config.Mutation cspec child)

    let private sampleDataset (rng: RandomSource) policy (allCases: TestCase<'a>[]) =
        match policy with
        | FullDataset -> allCases
        | Dropout(fraction, _) ->
            let sample = Sampling.sampleFraction rng fraction allCases

            if sample.Length = 0 then
                invalidArg (nameof policy) "Dropout must retain at least one test case."

            sample

    let private validateConfig (cspec: CompiledSpec<'a>) (config: RunConfig<'a>) (testCases: TestCase<'a>[]) =
        if isNull testCases || testCases.Length = 0 then
            invalidArg (nameof testCases) "At least one test case is required."

        if config.Mu <= 0 then
            invalidArg (nameof config.Mu) "Mu must be positive."

        if config.Lambda <= 0 then
            invalidArg (nameof config.Lambda) "Lambda must be positive."

        if config.RandomImmigrants < 0 then
            invalidArg (nameof config.RandomImmigrants) "RandomImmigrants cannot be negative."

        if config.MaxDegreeOfParallelism <= 0 then
            invalidArg (nameof config.MaxDegreeOfParallelism) "MaxDegreeOfParallelism must be positive."

        if config.MaxGenerations <= 0 then
            invalidArg (nameof config.MaxGenerations) "MaxGenerations must be positive."

        match config.Replacement with
        | MuCommaLambda when config.Lambda + config.RandomImmigrants < config.Mu ->
            invalidArg (nameof config.Lambda) "Comma replacement requires lambda plus immigrants to be at least mu."
        | _ -> ()

        match config.Dataset with
        | FullDataset -> ()
        | Dropout(fraction, resampleEvery) ->
            Sampling.requireProbability (nameof fraction) fraction

            if fraction <= 0.0 then
                invalidArg (nameof fraction) "Dropout fraction must be greater than zero."

            if resampleEvery <= 0 then
                invalidArg (nameof resampleEvery) "resampleEvery must be positive."

        match config.InitialGenome with
        | Some genome -> validateGenome cspec genome
        | None -> ()

        match config.ResumeFrom with
        | Some checkpoint ->
            if checkpoint.Generation < 0 then
                invalidArg (nameof config.ResumeFrom) "Checkpoint generation cannot be negative."

            if isNull checkpoint.Population || checkpoint.Population.Length <> config.Mu then
                invalidArg (nameof config.ResumeFrom) "Checkpoint population must contain exactly mu individuals."

            checkpoint.Population
            |> Array.iter (fun individual -> validateGenome cspec individual.Genome)

            match config.Dataset with
            | Dropout _ ->
                invalidArg
                    (nameof config.ResumeFrom)
                    "Resuming dropout runs requires a saved sample and is not supported."
            | FullDataset -> ()
        | None -> ()

    let private bestIndividual population =
        population
        |> Array.minBy (fun individual -> individual.Loss, individual.Complexity)

    /// Runs a deterministic (mu + lambda) or (mu, lambda) CGP search.
    /// Lambda is always the total number of offspring, never offspring per parent.
    let run
        (cspec: CompiledSpec<'a>)
        (config: RunConfig<'a>)
        (evaluator: Evaluator<'a>)
        (testCases: TestCase<'a>[])
        (cancellationToken: CancellationToken)
        (progress: IProgress<GenerationStats> option)
        =

        validateConfig cspec config testCases
        let master = RandomSource config.Seed
        let initialDataset = sampleDataset master config.Dataset testCases

        let initialParents, initialEvaluations, firstGeneration =
            match config.ResumeFrom with
            | Some checkpoint ->
                master.Restore checkpoint.RandomState
                checkpoint.Population, 0, checkpoint.Generation + 1
            | None ->
                let initialGenomes =
                    Array.init config.Mu (fun index ->
                        match index, config.InitialGenome with
                        | 0, Some genome -> copyGenome genome
                        | _ -> randomGenome cspec master)

                let parents = evaluateGenomes config cspec evaluator initialDataset initialGenomes
                parents, parents.Length, 1

        let rec loop generation evaluations dataset parents =
            if cancellationToken.IsCancellationRequested then
                { Status = Cancelled
                  Generations = generation - 1
                  Evaluations = evaluations
                  RandomState = master.State
                  Best = bestIndividual parents
                  Population = parents }
            elif generation > config.MaxGenerations then
                { Status = Completed
                  Generations = generation - 1
                  Evaluations = evaluations
                  RandomState = master.State
                  Best = bestIndividual parents
                  Population = parents }
            else
                let resample =
                    match config.Dataset with
                    | Dropout(_, every) -> generation % every = 0
                    | FullDataset -> false

                let dataset', parents', reevaluations =
                    if resample then
                        let freshDataset = sampleDataset master config.Dataset testCases

                        let reevaluated =
                            evaluateGenomes
                                config
                                cspec
                                evaluator
                                freshDataset
                                (parents |> Array.map (fun parent -> parent.Genome))

                        freshDataset, reevaluated, parents.Length
                    else
                        dataset, parents, 0

                let childSeeds = Array.init config.Lambda (fun _ -> master.NextInt Int32.MaxValue)

                let children =
                    childSeeds
                    |> Array.collect (fun seed ->
                        let local = RandomSource seed
                        breed { config with Lambda = 1 } cspec local parents')

                let immigrantGenomes =
                    Array.init config.RandomImmigrants (fun _ -> randomGenome cspec master)

                let offspring = Array.append children immigrantGenomes
                let evaluatedOffspring = evaluateGenomes config cspec evaluator dataset' offspring

                let candidates =
                    match config.Replacement with
                    | MuPlusLambda ->
                        Array.append
                            (parents' |> Array.map (fun parent -> parent, 1))
                            (evaluatedOffspring |> Array.map (fun child -> child, 0))
                    | MuCommaLambda -> evaluatedOffspring |> Array.map (fun child -> child, 0)

                let nextParents = selectPopulation config.Mu config.Selection candidates
                let evaluations' = evaluations + reevaluations + evaluatedOffspring.Length
                let best = bestIndividual nextParents

                let stats =
                    { Generation = generation
                      Evaluations = evaluations'
                      DatasetSize = dataset'.Length
                      BestLoss = best.Loss
                      BestComplexity = best.Complexity
                      MedianLoss = medianLoss nextParents }

                progress |> Option.iter (fun reporter -> reporter.Report stats)

                match config.TerminateWhen with
                | Some stop when stop stats ->
                    { Status = Terminated
                      Generations = generation
                      Evaluations = evaluations'
                      RandomState = master.State
                      Best = best
                      Population = nextParents }
                | _ -> loop (generation + 1) evaluations' dataset' nextParents

        loop firstGeneration initialEvaluations initialDataset initialParents
