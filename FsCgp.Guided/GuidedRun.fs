namespace FsCgp.Guided

open System
open System.Security.Cryptography
open System.Text
open System.Threading
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun

/// Application-specific metrics that are safe to share with a proposal provider.
/// Raw evaluation rows intentionally have no place in this contract.
type CandidateDiagnostics =
    { Metrics: Map<string, float>
      Tags: Map<string, string>
      BehaviorSignature: float[] option }

/// Converts an evaluated individual into safe, application-specific diagnostics.
type CandidateDescriber<'a> = Individual<'a> -> CandidateDiagnostics

type CandidateSummary =
    { Fingerprint: string
      Loss: float
      Complexity: int
      ActiveNodeCount: int
      Program: string
      Metrics: Map<string, float>
      Tags: Map<string, string>
      BehaviorSignature: float[] option }

type PrimitiveSummary =
    { Key: string
      Arity: int
      Description: string }

type GuidanceTier =
    | Fast
    | DeepReview

/// A complete, data-free request to an optional guided proposal provider.
type GuidanceRequest =
    { Tier: GuidanceTier
      Generation: int
      ProblemDescription: string
      Inputs: NamedInput list
      Primitives: PrimitiveSummary list
      Leaders: CandidateSummary list
      RecentEvents: string list
      Drafts: SemanticProgram list
      RequestedCount: int }

type GuidanceResponse =
    { Model: string
      ResponseId: string option
      PromptFingerprint: string option
      Proposals: SemanticProgram list }

/// A provider can use an LLM, a database of prior programs, or a hand-written heuristic.
type GuidanceProvider = GuidanceRequest * CancellationToken -> Async<Result<GuidanceResponse, string>>

/// Conventional mutation and recombination choices used for the majority of offspring.
type PortfolioOperator =
    | SingleActive
    | PointExpectedOne
    | WholeNodeExpectedOnePointFive
    | SubgraphThenSingleActive
    | RandomImmigrant

type OperatorPortfolio = { Operators: PortfolioOperator array }

type GuidanceSchedule =
    { ConventionalWarmupGenerations: int
      GuidanceIntervalGenerations: int
      GuidanceFraction: float
      MinimumGuidedOffspring: int
      MaximumGuidedOffspring: int
      FastProposalLimit: int
      DeepReviewEveryGuidanceEpochs: int }

type GuidedConfiguration<'a> =
    { Evolution: RunConfig<'a>
      Inputs: NamedInput array
      Constants: ConstantCodec<'a> option
      ProblemDescription: string
      Describe: CandidateDescriber<'a>
      GuidanceProvider: GuidanceProvider
      Schedule: GuidanceSchedule
      Portfolio: OperatorPortfolio }

type GuidanceEvent =
    { Generation: int
      Tier: GuidanceTier option
      ProposalId: string option
      Model: string option
      Outcome: string
      Detail: string }

/// Direct, post-evaluation evidence for a compiled semantic proposal.  This
/// does not attempt to infer descendant lineage after ordinary mutation.
type ProposalEvaluation =
    { Generation: int
      Tier: GuidanceTier
      ProposalId: string
      Model: string
      Fitness: float
      IncumbentFitness: float
      OffspringRank: int
      SurvivedSelection: bool
      BeatIncumbent: bool }

type GuidedRunResult<'a> =
    { Run: RunResult<'a>
      GuidanceEvents: GuidanceEvent array
      ProposalEvaluations: ProposalEvaluation array }

type private ProposalOrigin =
    { Generation: int
      Tier: GuidanceTier
      ProposalId: string
      Model: string
      Fingerprint: string }

module OperatorPortfolio =
    let standard =
        { Operators =
            [| SingleActive
               PointExpectedOne
               WholeNodeExpectedOnePointFive
               SubgraphThenSingleActive
               RandomImmigrant |] }

module GuidanceSchedule =
    let standard =
        { ConventionalWarmupGenerations = 32
          GuidanceIntervalGenerations = 16
          GuidanceFraction = 0.10
          MinimumGuidedOffspring = 8
          MaximumGuidedOffspring = 32
          FastProposalLimit = 8
          DeepReviewEveryGuidanceEpochs = 4 }

module GuidedConfiguration =
    /// Creates an opt-in guided configuration with conservative default scheduling.
    let create
        (evolution: RunConfig<'a>)
        (inputs: NamedInput array)
        (problemDescription: string)
        (describe: CandidateDescriber<'a>)
        (guidanceProvider: GuidanceProvider)
        : GuidedConfiguration<'a> =
        { Evolution = evolution
          Inputs = inputs
          Constants = None
          ProblemDescription = problemDescription
          Describe = describe
          GuidanceProvider = guidanceProvider
          Schedule = GuidanceSchedule.standard
          Portfolio = OperatorPortfolio.standard }

    let withConstants (constants: ConstantCodec<'a>) (configuration: GuidedConfiguration<'a>) =
        { configuration with
            Constants = Some constants }

    /// Keeps the same conventional portfolio and evaluation budget while disabling
    /// all external proposals.  Use this as the matched control for an ablation.
    let withGuidanceDisabled (configuration: GuidedConfiguration<'a>) =
        { configuration with
            Schedule =
                { configuration.Schedule with
                    GuidanceFraction = 0.0
                    MinimumGuidedOffspring = 0
                    MaximumGuidedOffspring = 0 } }

module GuidedRun =
    let private sha256 (value: string) : string =
        value |> Encoding.UTF8.GetBytes |> SHA256.HashData |> Convert.ToHexString

    let private genomeFingerprint constantCodec genome =
        let constants =
            genomeConstants genome
            |> Array.map (fun value ->
                match constantCodec with
                | Some codec -> codec.Encode value
                | None -> string value)
            |> String.concat "|"

        let genes = genomeGenes genome |> Array.map string |> String.concat ","
        $"{genes}|{constants}" |> sha256

    let private primitiveCatalog cspec =
        cspec.FtbleWithConst
        |> Array.filter (fun primitive -> primitive.Key <> "const")
        |> Array.map (fun primitive ->
            { Key = primitive.Key
              Arity = primitive.Arity
              Description = primitive.Desc })
        |> Array.toList

    let private summarize configuration cspec individual =
        let diagnostics = configuration.Describe individual

        { Fingerprint = genomeFingerprint configuration.Constants individual.Genome
          Loss = individual.Loss
          Complexity = individual.Complexity
          ActiveNodeCount = activeGenes cspec individual.Genome |> Array.filter id |> Array.length
          Program = printGenome cspec individual.Genome
          Metrics = diagnostics.Metrics
          Tags = diagnostics.Tags
          BehaviorSignature = diagnostics.BehaviorSignature }

    let private structuralDistance cspec left right =
        let leftMask = activeGenes cspec left.Genome
        let rightMask = activeGenes cspec right.Genome

        let intersection =
            Array.zip leftMask rightMask
            |> Array.sumBy (fun (leftActive, rightActive) -> if leftActive && rightActive then 1 else 0)

        let union =
            Array.zip leftMask rightMask
            |> Array.sumBy (fun (leftActive, rightActive) -> if leftActive || rightActive then 1 else 0)

        if union = 0 then
            0.0
        else
            1.0 - float intersection / float union

    /// Selects quality leaders first, then structurally diverse candidates for the provider context.
    let private selectLeaders cspec constantCodec (parents: Individual<'a>[]) =
        let ordered =
            parents
            |> Array.sortBy (fun individual -> individual.Loss, individual.Complexity)

        let first = ordered |> Array.truncate 3 |> Array.toList

        let rec addDiverse (selected: Individual<'a> list) (remaining: Individual<'a>[]) : Individual<'a> list =
            if selected.Length >= 6 || remaining.Length = 0 then
                selected
            else
                let candidate =
                    remaining
                    |> Array.maxBy (fun individual ->
                        let diversity = selected |> List.averageBy (structuralDistance cspec individual)

                        diversity, -individual.Loss, -float individual.Complexity)

                let candidateFingerprint = genomeFingerprint constantCodec candidate.Genome

                let rest =
                    remaining
                    |> Array.filter (fun individual ->
                        genomeFingerprint constantCodec individual.Genome <> candidateFingerprint)

                addDiverse (selected @ [ candidate ]) rest

        let selectedFingerprints =
            first
            |> List.map (fun individual -> genomeFingerprint constantCodec individual.Genome)
            |> Set.ofList

        let remaining =
            ordered
            |> Array.filter (fun individual ->
                selectedFingerprints
                |> Set.contains (genomeFingerprint constantCodec individual.Genome)
                |> not)

        addDiverse first remaining

    let private selectTwoParents (rng: RandomSource) (parents: Individual<'a>[]) =
        let left = parents.[rng.NextInt parents.Length]

        if parents.Length = 1 then
            left, left
        else
            let mutable right = parents.[rng.NextInt parents.Length]

            while obj.ReferenceEquals(left.Genome, right.Genome) do
                right <- parents.[rng.NextInt parents.Length]

            left, right

    let private conventionalChild cspec portfolio (seed: int) (parents: Individual<'a>[]) =
        let rng = RandomSource seed
        let operators = portfolio.Operators

        if isNull operators || operators.Length = 0 then
            invalidArg (nameof portfolio) "The operator portfolio cannot be empty."

        let operator = operators.[rng.NextInt operators.Length]
        let left, right = selectTwoParents rng parents
        let expectedOneRate = 1.0 / float (cspec.GenomeSize + cspec.NumCnsts)
        let expectedOnePointFiveRate = min 1.0 (1.5 / float cspec.Spec.NumNodes)

        match operator with
        | PortfolioOperator.SingleActive -> mutate rng MutationPolicy.SingleActive cspec left.Genome
        | PortfolioOperator.PointExpectedOne -> mutate rng (MutationPolicy.Point expectedOneRate) cspec left.Genome
        | PortfolioOperator.WholeNodeExpectedOnePointFive ->
            mutate rng (MutationPolicy.WholeNode expectedOnePointFiveRate) cspec left.Genome
        | PortfolioOperator.SubgraphThenSingleActive ->
            crossover rng (CrossoverPolicy.Subgraph 1.0) cspec left.Genome right.Genome
            |> mutate rng MutationPolicy.SingleActive cspec
        | PortfolioOperator.RandomImmigrant -> randomGenome cspec rng

    let private shouldGuide schedule generation =
        schedule.ConventionalWarmupGenerations >= 0
        && schedule.GuidanceIntervalGenerations > 0
        && generation > schedule.ConventionalWarmupGenerations
        && (generation - schedule.ConventionalWarmupGenerations) % schedule.GuidanceIntervalGenerations = 0

    let private guidedSlotCount schedule lambda =
        let requested =
            int (Math.Round(float lambda * schedule.GuidanceFraction, MidpointRounding.AwayFromZero))

        let minimum = min lambda (max 0 schedule.MinimumGuidedOffspring)
        let maximum = min lambda (max minimum schedule.MaximumGuidedOffspring)
        min maximum (max minimum requested)

    let private validateConfiguration cspec configuration =
        if isNull configuration.Inputs then
            invalidArg (nameof configuration.Inputs) "Guided evolution requires named inputs."

        if configuration.Inputs.Length <> cspec.Spec.NumInputs then
            invalidArg (nameof configuration.Inputs) "Named inputs must match the CGP input count."

        if String.IsNullOrWhiteSpace configuration.ProblemDescription then
            invalidArg (nameof configuration.ProblemDescription) "A problem description is required."

        if configuration.Evolution.RandomImmigrants <> 0 then
            invalidArg
                (nameof configuration.Evolution.RandomImmigrants)
                "Guided evolution owns the complete lambda batch; set RandomImmigrants to zero."

        if
            configuration.Schedule.GuidanceFraction < 0.0
            || configuration.Schedule.GuidanceFraction > 1.0
        then
            invalidArg (nameof configuration.Schedule.GuidanceFraction) "GuidanceFraction must be between zero and one."

    /// Runs a deterministic conventional portfolio and periodically augments it with
    /// bounded semantic proposals from the supplied provider.  Failed, invalid, or
    /// duplicate proposals are replaced with conventional offspring rather than
    /// ending the search.
    let runAsync
        (cspec: CompiledSpec<'a>)
        (configuration: GuidedConfiguration<'a>)
        (evaluator: Evaluator<'a>)
        (testCases: TestCase<'a> array)
        (cancellationToken: CancellationToken)
        (progress: IProgress<GenerationStats> option)
        : Async<Result<GuidedRunResult<'a>, string>> =

        async {
            validateConfiguration cspec configuration
            let events = ResizeArray<GuidanceEvent>()
            let proposalOrigins = Collections.Generic.Dictionary<int, ProposalOrigin list>()
            let proposalEvaluations = ResizeArray<ProposalEvaluation>()
            let primitiveSummaries = primitiveCatalog cspec

            let record generation tier proposalId model outcome detail =
                events.Add
                    { Generation = generation
                      Tier = tier
                      ProposalId = proposalId
                      Model = model
                      Outcome = outcome
                      Detail = detail }

            let makeRequest tier generation leaders recent drafts requestedCount =
                { Tier = tier
                  Generation = generation
                  ProblemDescription = configuration.ProblemDescription
                  Inputs = configuration.Inputs |> Array.toList
                  Primitives = primitiveSummaries
                  Leaders = leaders |> List.map (summarize configuration cspec)
                  RecentEvents = recent
                  Drafts = drafts
                  RequestedCount = requestedCount }

            let provider: OffspringProvider<'a> =
                fun (_, context, cancellation) ->
                    async {
                        if cancellation.IsCancellationRequested then
                            return Error "Guided evolution was cancelled."
                        elif
                            not (shouldGuide configuration.Schedule context.Generation)
                            || guidedSlotCount configuration.Schedule context.RequiredCount = 0
                        then
                            return
                                context.ChildSeeds
                                |> Array.map (fun seed ->
                                    conventionalChild cspec configuration.Portfolio seed context.Parents)
                                |> Ok
                        else
                            let requested = guidedSlotCount configuration.Schedule context.RequiredCount
                            let leaders = selectLeaders cspec configuration.Constants context.Parents

                            let recent =
                                events
                                |> Seq.rev
                                |> Seq.truncate 12
                                |> Seq.map (fun event -> $"g{event.Generation}: {event.Outcome} {event.Detail}")
                                |> Seq.toList

                            let fastRequest =
                                makeRequest
                                    Fast
                                    context.Generation
                                    leaders
                                    recent
                                    []
                                    (min requested configuration.Schedule.FastProposalLimit)

                            record context.Generation (Some Fast) None None "requested" "semantic proposals"
                            let! fastResult = configuration.GuidanceProvider(fastRequest, cancellation)

                            let! selectedResponse =
                                async {
                                    match fastResult with
                                    | Error message ->
                                        record context.Generation (Some Fast) None None "fallback" message
                                        return None
                                    | Ok fastResponse ->
                                        record
                                            context.Generation
                                            (Some Fast)
                                            None
                                            (Some fastResponse.Model)
                                            "received"
                                            $"{fastResponse.Proposals.Length} proposals"

                                        let epoch =
                                            (context.Generation - configuration.Schedule.ConventionalWarmupGenerations)
                                            / configuration.Schedule.GuidanceIntervalGenerations

                                        let reviewDue =
                                            configuration.Schedule.DeepReviewEveryGuidanceEpochs > 0
                                            && epoch % configuration.Schedule.DeepReviewEveryGuidanceEpochs = 0

                                        if not reviewDue then
                                            return Some(Fast, fastResponse)
                                        else
                                            let reviewRequest =
                                                makeRequest
                                                    DeepReview
                                                    context.Generation
                                                    leaders
                                                    recent
                                                    fastResponse.Proposals
                                                    requested

                                            record
                                                context.Generation
                                                (Some DeepReview)
                                                None
                                                None
                                                "requested"
                                                "review fast proposals"

                                            let! reviewResult =
                                                configuration.GuidanceProvider(reviewRequest, cancellation)

                                            match reviewResult with
                                            | Ok reviewed when not reviewed.Proposals.IsEmpty ->
                                                record
                                                    context.Generation
                                                    (Some DeepReview)
                                                    None
                                                    (Some reviewed.Model)
                                                    "received"
                                                    $"{reviewed.Proposals.Length} reviewed proposals"

                                                return Some(DeepReview, reviewed)
                                            | Ok _ ->
                                                record
                                                    context.Generation
                                                    (Some DeepReview)
                                                    None
                                                    None
                                                    "fallback"
                                                    "empty review"

                                                return Some(Fast, fastResponse)
                                            | Error message ->
                                                record context.Generation (Some DeepReview) None None "fallback" message
                                                return Some(Fast, fastResponse)
                                }

                            let direct =
                                match selectedResponse with
                                | None -> []
                                | Some(responseTier, response) ->
                                    let leadersByFingerprint =
                                        leaders
                                        |> List.map (fun individual ->
                                            genomeFingerprint configuration.Constants individual.Genome, individual)
                                        |> Map.ofList

                                    let existing =
                                        context.Parents
                                        |> Array.map (fun individual ->
                                            genomeFingerprint configuration.Constants individual.Genome)
                                        |> Set.ofArray

                                    let _, compiled =
                                        response.Proposals
                                        |> List.truncate requested
                                        |> List.fold
                                            (fun (fingerprints, results) proposal ->
                                                let donor =
                                                    proposal.ParentIds
                                                    |> List.tryPick (fun parentId ->
                                                        Map.tryFind parentId leadersByFingerprint)
                                                    |> Option.defaultValue leaders.Head

                                                match
                                                    SemanticCompiler.compile
                                                        cspec
                                                        configuration.Inputs
                                                        configuration.Constants
                                                        donor.Genome
                                                        proposal
                                                with
                                                | Error errors ->
                                                    record
                                                        context.Generation
                                                        (Some responseTier)
                                                        (Some proposal.Id)
                                                        (Some response.Model)
                                                        "rejected"
                                                        (errors |> List.map string |> String.concat "; ")

                                                    fingerprints, results
                                                | Ok genome ->
                                                    let fingerprint = genomeFingerprint configuration.Constants genome

                                                    if Set.contains fingerprint fingerprints then
                                                        record
                                                            context.Generation
                                                            (Some responseTier)
                                                            (Some proposal.Id)
                                                            (Some response.Model)
                                                            "duplicate"
                                                            fingerprint

                                                        fingerprints, results
                                                    else
                                                        record
                                                            context.Generation
                                                            (Some responseTier)
                                                            (Some proposal.Id)
                                                            (Some response.Model)
                                                            "compiled"
                                                            fingerprint

                                                        let origin =
                                                            { Generation = context.Generation
                                                              Tier = responseTier
                                                              ProposalId = proposal.Id
                                                              Model = response.Model
                                                              Fingerprint = fingerprint }

                                                        Set.add fingerprint fingerprints, results @ [ origin, genome ])
                                            (existing, [])

                                    compiled

                            let directGenomes = direct |> List.map snd

                            if not direct.IsEmpty then
                                proposalOrigins.[context.Generation] <- direct |> List.map fst

                            let guidedFallbackCount = requested - directGenomes.Length

                            let guidedFallbacks =
                                [ for index in 0 .. guidedFallbackCount - 1 do
                                      let seed = context.ChildSeeds.[direct.Length + index]
                                      yield conventionalChild cspec configuration.Portfolio seed context.Parents ]

                            let conventional =
                                [ for index in requested .. context.RequiredCount - 1 do
                                      yield
                                          conventionalChild
                                              cspec
                                              configuration.Portfolio
                                              context.ChildSeeds.[index]
                                              context.Parents ]

                            return Ok(Array.ofList (directGenomes @ guidedFallbacks @ conventional))
                    }

            let generationObserver =
                { new IProgress<GenerationEvaluation<'a>> with
                    member _.Report(snapshot) =
                        match proposalOrigins.TryGetValue snapshot.Generation with
                        | false, _ -> ()
                        | true, origins ->
                            let incumbentFitness =
                                snapshot.Parents
                                |> Array.minBy _.Loss
                                |> fun individual -> -individual.Loss

                            let rankedOffspring = snapshot.Offspring |> Array.sortBy _.Loss

                            let survivorFingerprints =
                                snapshot.Survivors
                                |> Array.map (fun individual ->
                                    genomeFingerprint configuration.Constants individual.Genome)
                                |> Set.ofArray

                            for origin in origins do
                                match
                                    snapshot.Offspring
                                    |> Array.tryFind (fun individual ->
                                        genomeFingerprint configuration.Constants individual.Genome = origin.Fingerprint)
                                with
                                | None -> ()
                                | Some individual ->
                                    let rank =
                                        rankedOffspring
                                        |> Array.findIndex (fun candidate ->
                                            genomeFingerprint configuration.Constants candidate.Genome = origin.Fingerprint)
                                        |> (+) 1

                                    let fitness = -individual.Loss

                                    proposalEvaluations.Add
                                        { Generation = origin.Generation
                                          Tier = origin.Tier
                                          ProposalId = origin.ProposalId
                                          Model = origin.Model
                                          Fitness = fitness
                                          IncumbentFitness = incumbentFitness
                                          OffspringRank = rank
                                          SurvivedSelection = Set.contains origin.Fingerprint survivorFingerprints
                                          BeatIncumbent = fitness > incumbentFitness } }

            let! result =
                runWithOffspringProviderObservedAsync
                    cspec
                    configuration.Evolution
                    provider
                    evaluator
                    testCases
                    cancellationToken
                    generationObserver
                    progress

            return
                result
                |> Result.map (fun run ->
                    { Run = run
                      GuidanceEvents = events.ToArray()
                      ProposalEvaluations = proposalEvaluations.ToArray() })
        }
