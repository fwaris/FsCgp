namespace FsCgp

open System
open System.IO
open System.Text

/// An operation that may appear in a CGP node. Key is persisted in checkpoints;
/// it must remain stable when a saved genome is resumed.
type Func<'a> =
    { Key: string
      F: 'a[] -> 'a
      Arity: int
      Desc: string }

/// Ephemeral constants and their evolution policy.
type ConstSpec<'a> =
    { NumConstants: int
      ConstGen: RandomSource -> 'a
      Evolve: RandomSource -> 'a -> 'a
      Equals: 'a -> 'a -> bool }

/// Immutable-by-convention genome. Library operations always clone before mutation.
type Genome<'a> =
    internal
        { Genes: int[]
          Constants: 'a[] }

/// User supplied CGP topology and primitive set.
type CgpSpec<'a> =
    { NumInputs: int
      NumOutputs: int
      NumNodes: int
      BackLevel: int option
      FunctionTable: Func<'a>[]
      Constants: ConstSpec<'a> option }

/// Validated, derived CGP topology. Create this only through CgpBase.compile.
type CompiledSpec<'a> =
    { Spec: CgpSpec<'a>
      NodeLen: int
      OutputOffset: int
      GenomeSize: int
      RefSize: int
      NodesEndIdx: int
      MaxArity: int
      FtbleWithConst: Func<'a>[]
      NumCnsts: int
      FConstIdx: int option
      EffectiveBackLevel: int }

/// Mutation policies use distinct valid alleles and never mutate shared state.
type MutationPolicy =
    | Point of rate: float
    | SingleActive
    | WholeNode of rate: float

/// Recombination policies. Probability determines how often the policy is used
/// while breeding; every resulting child may still receive mutation.
type CrossoverPolicy =
    | MutationOnly
    | NodeOnePoint of probability: float
    | Subgraph of probability: float

module CgpBase =
    let floatConsts numConstants maxValue =
        if numConstants <= 0 then
            invalidArg (nameof numConstants) "At least one constant is required."

        if maxValue < 0.0 then
            invalidArg (nameof maxValue) "maxValue cannot be negative."

        { NumConstants = numConstants
          ConstGen = fun rng -> (rng.NextDouble() * 2.0 - 1.0) * maxValue
          Evolve = fun rng value -> value + (rng.NextDouble() * 2.0 - 1.0)
          Equals = (=) }

    let intConsts numConstants maxValue =
        if numConstants <= 0 then
            invalidArg (nameof numConstants) "At least one constant is required."

        if maxValue < 0 then
            invalidArg (nameof maxValue) "maxValue cannot be negative."

        { NumConstants = numConstants
          ConstGen = fun rng -> rng.NextInt(-maxValue, maxValue + 1)
          Evolve = fun rng value -> if rng.NextDouble() < 0.5 then value - 1 else value + 1
          Equals = (=) }

    let private validatePrimitive (primitive: Func<'a>) =
        if String.IsNullOrWhiteSpace primitive.Key then
            invalidArg (nameof primitive) "Primitive keys cannot be empty."

        if primitive.Arity < 0 then
            invalidArg (nameof primitive) "Primitive arity cannot be negative."

    /// Validates a public specification and derives index arithmetic once.
    let compile (spec: CgpSpec<'a>) =
        if spec.NumInputs <= 0 then
            invalidArg (nameof spec.NumInputs) "NumInputs must be positive."

        if spec.NumOutputs <= 0 then
            invalidArg (nameof spec.NumOutputs) "NumOutputs must be positive."

        if spec.NumNodes <= 0 then
            invalidArg (nameof spec.NumNodes) "NumNodes must be positive."

        if spec.FunctionTable.Length = 0 then
            invalidArg (nameof spec.FunctionTable) "FunctionTable cannot be empty."

        spec.FunctionTable |> Array.iter validatePrimitive

        let duplicateKey =
            spec.FunctionTable
            |> Array.groupBy (fun primitive -> primitive.Key)
            |> Array.tryFind (fun (_, values) -> values.Length > 1)

        match duplicateKey with
        | Some(key, _) -> invalidArg (nameof spec.FunctionTable) $"Primitive key '{key}' is duplicated."
        | None -> ()

        match spec.Constants with
        | Some constants when constants.NumConstants <= 0 ->
            invalidArg (nameof spec.Constants) "NumConstants must be positive when constants are enabled."
        | Some _ when spec.FunctionTable |> Array.exists (fun primitive -> primitive.Key = "const") ->
            invalidArg (nameof spec.FunctionTable) "'const' is reserved when ephemeral constants are enabled."
        | _ -> ()

        let effectiveBackLevel =
            match spec.BackLevel with
            | Some value when value < 0 -> invalidArg (nameof spec.BackLevel) "BackLevel cannot be negative."
            | Some value -> min value spec.NumNodes
            | None -> spec.NumNodes

        let functionTable, constantIndex =
            match spec.Constants with
            | None -> spec.FunctionTable, None
            | Some _ ->
                let constant =
                    { Key = "const"
                      F = fun values -> values.[0]
                      Arity = 1
                      Desc = "const" }

                Array.append [| constant |] spec.FunctionTable, Some 0

        let maxArity =
            functionTable
            |> Array.maxBy (fun primitive -> primitive.Arity)
            |> fun primitive -> primitive.Arity

        let nodeLen = 1 + maxArity
        let outputOffset = nodeLen * spec.NumNodes

        { Spec = spec
          NodeLen = nodeLen
          OutputOffset = outputOffset
          GenomeSize = outputOffset + spec.NumOutputs
          RefSize = spec.NumInputs + spec.NumNodes
          NodesEndIdx = outputOffset - 1
          MaxArity = maxArity
          FtbleWithConst = functionTable
          NumCnsts =
            spec.Constants
            |> Option.map (fun constants -> constants.NumConstants)
            |> Option.defaultValue 0
          FConstIdx = constantIndex
          EffectiveBackLevel = effectiveBackLevel }

    let isInput (cspec: CompiledSpec<'a>) nodeId = nodeId < cspec.Spec.NumInputs
    let isOutputGene (cspec: CompiledSpec<'a>) geneIndex = geneIndex >= cspec.OutputOffset

    let isFunctionGene (cspec: CompiledSpec<'a>) geneIndex =
        geneIndex < cspec.OutputOffset && geneIndex % cspec.NodeLen = 0

    let genomeOffset (cspec: CompiledSpec<'a>) nodeId =
        (nodeId - cspec.Spec.NumInputs) * cspec.NodeLen

    let nodeIdForGene (cspec: CompiledSpec<'a>) geneIndex =
        (geneIndex / cspec.NodeLen) + cspec.Spec.NumInputs

    let isConstant (cspec: CompiledSpec<'a>) functionId =
        match cspec.FConstIdx with
        | Some constantIndex -> functionId = constantIndex
        | None -> false

    /// Legal sources are all inputs plus the previous levels-back computational nodes.
    let connectionSources (cspec: CompiledSpec<'a>) nodeId =
        let functionIndex = nodeId - cspec.Spec.NumInputs
        let firstFunctionIndex = max 0 (functionIndex - cspec.EffectiveBackLevel)

        Array.append
            [| 0 .. cspec.Spec.NumInputs - 1 |]
            [| for index in firstFunctionIndex .. functionIndex - 1 -> cspec.Spec.NumInputs + index |]

    let private contains value (items: int[]) = items |> Array.exists ((=) value)

    let validateGenome (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        if isNull genome.Genes || genome.Genes.Length <> cspec.GenomeSize then
            invalidArg (nameof genome) "Genome has an invalid gene count."

        if isNull genome.Constants || genome.Constants.Length <> cspec.NumCnsts then
            invalidArg (nameof genome) "Genome has an invalid constant count."

        for nodeIndex in 0 .. cspec.Spec.NumNodes - 1 do
            let nodeId = cspec.Spec.NumInputs + nodeIndex
            let offset = genomeOffset cspec nodeId
            let functionId = genome.Genes.[offset]

            if functionId < 0 || functionId >= cspec.FtbleWithConst.Length then
                invalidArg (nameof genome) "Genome contains an invalid function index."

            let legalSources = connectionSources cspec nodeId

            for localIndex in 1 .. cspec.NodeLen - 1 do
                let value = genome.Genes.[offset + localIndex]

                if isConstant cspec functionId && localIndex = 1 then
                    if value < 0 || value >= cspec.NumCnsts then
                        invalidArg (nameof genome) "Genome contains an invalid constant reference."
                elif not (contains value legalSources) then
                    invalidArg (nameof genome) "Genome contains a connection outside its levels-back range."

        for geneIndex in cspec.OutputOffset .. cspec.GenomeSize - 1 do
            let source = genome.Genes.[geneIndex]

            if source < 0 || source >= cspec.RefSize then
                invalidArg (nameof genome) "Genome contains an invalid output reference."

    let copyGenome (genome: Genome<'a>) =
        { Genes = Array.copy genome.Genes
          Constants = Array.copy genome.Constants }

    /// Creates a validated genome from defensive copies of supplied loci.
    /// This is intended for structured program synthesis and checkpoint adapters;
    /// normal searches should continue to use randomGenome, mutate, and crossover.
    let tryCreateGenome (cspec: CompiledSpec<'a>) (genes: int[]) (constants: 'a[]) : Result<Genome<'a>, string> =
        try
            if isNull genes then
                Error "Genome genes cannot be null."
            elif isNull constants then
                Error "Genome constants cannot be null."
            else
                let genome =
                    { Genes = Array.copy genes
                      Constants = Array.copy constants }

                validateGenome cspec genome
                Ok genome
        with :? ArgumentException as error ->
            Error error.Message

    /// Returns a defensive copy of the structural genes for inspection.
    let genomeGenes (genome: Genome<'a>) = Array.copy genome.Genes

    /// Returns a defensive copy of the ephemeral constants for inspection.
    let genomeConstants (genome: Genome<'a>) = Array.copy genome.Constants

    let private randomSource (rng: RandomSource) (sources: int[]) = sources.[rng.NextInt sources.Length]

    /// Creates a valid random genome using only the supplied run-local RNG.
    let randomGenome (cspec: CompiledSpec<'a>) (rng: RandomSource) =
        let constants =
            match cspec.Spec.Constants with
            | None -> [||]
            | Some spec -> Array.init spec.NumConstants (fun _ -> spec.ConstGen rng)

        let genes = Array.zeroCreate cspec.GenomeSize

        for nodeIndex in 0 .. cspec.Spec.NumNodes - 1 do
            let nodeId = cspec.Spec.NumInputs + nodeIndex
            let offset = genomeOffset cspec nodeId
            let functionId = rng.NextInt cspec.FtbleWithConst.Length
            genes.[offset] <- functionId
            let legalSources = connectionSources cspec nodeId

            for localIndex in 1 .. cspec.NodeLen - 1 do
                genes.[offset + localIndex] <-
                    if isConstant cspec functionId && localIndex = 1 then
                        rng.NextInt cspec.NumCnsts
                    else
                        randomSource rng legalSources

        for outputIndex in cspec.OutputOffset .. cspec.GenomeSize - 1 do
            genes.[outputIndex] <- rng.NextInt cspec.RefSize

        { Genes = genes; Constants = constants }

    /// Fast, allocation-light evaluator. A returned evaluator is intentionally
    /// single-threaded; create one evaluator per concurrently evaluated genome.
    let evaluator (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        validateGenome cspec genome
        let functionOutputs: ('a[] * int) list[] = Array.zeroCreate cspec.RefSize
        let visited = Array.zeroCreate<bool> cspec.RefSize
        let mutable functionCalls: (int * (('a[] * int) list -> unit)) list = []
        let mutable inputs = Unchecked.defaultof<'a[]>

        let rec processNode ((output, outputIndex): 'a[] * int) nodeId =
            if visited.[nodeId] then
                functionOutputs.[nodeId] <- (output, outputIndex) :: functionOutputs.[nodeId]
            elif isInput cspec nodeId then
                let valueFunction (outputs: ('a[] * int) list) =
                    let value = inputs.[nodeId]

                    for destination, destinationIndex in outputs do
                        destination.[destinationIndex] <- value

                visited.[nodeId] <- true
                functionOutputs.[nodeId] <- [ (output, outputIndex) ]
                functionCalls <- (nodeId, valueFunction) :: functionCalls
            else
                let offset = genomeOffset cspec nodeId
                let functionId = genome.Genes.[offset]
                let primitive = cspec.FtbleWithConst.[functionId]
                visited.[nodeId] <- true
                functionOutputs.[nodeId] <- [ (output, outputIndex) ]

                if isConstant cspec functionId then
                    let valueFunction (outputs: ('a[] * int) list) =
                        let value = genome.Constants.[genome.Genes.[offset + 1]]

                        for destination, destinationIndex in outputs do
                            destination.[destinationIndex] <- value

                    functionCalls <- (nodeId, valueFunction) :: functionCalls
                else
                    let primitiveInputs = Array.zeroCreate primitive.Arity

                    for index in 0 .. primitive.Arity - 1 do
                        processNode (primitiveInputs, index) genome.Genes.[offset + 1 + index]

                    let valueFunction (outputs: ('a[] * int) list) =
                        let value = primitive.F primitiveInputs

                        for destination, destinationIndex in outputs do
                            destination.[destinationIndex] <- value

                    functionCalls <- (nodeId, valueFunction) :: functionCalls

        let output = Array.zeroCreate cspec.Spec.NumOutputs

        for outputIndex in 0 .. cspec.Spec.NumOutputs - 1 do
            processNode (output, outputIndex) genome.Genes.[cspec.OutputOffset + outputIndex]

        let orderedCalls = List.rev functionCalls

        fun (realInputs: 'a[]) ->
            if isNull realInputs || realInputs.Length <> cspec.Spec.NumInputs then
                invalidArg (nameof realInputs) "Input length does not match NumInputs."

            inputs <- realInputs

            for nodeId, valueFunction in orderedCalls do
                valueFunction functionOutputs.[nodeId]

            Array.copy output

    /// Reference evaluator used for validation and tests. It allocates per call.
    let evalGenome (cspec: CompiledSpec<'a>) (genome: Genome<'a>) (inputs: 'a[]) =
        validateGenome cspec genome

        if isNull inputs || inputs.Length <> cspec.Spec.NumInputs then
            invalidArg (nameof inputs) "Input length does not match NumInputs."

        let values = Array.zeroCreate<'a> cspec.Spec.NumNodes
        let hasValue = Array.zeroCreate<bool> cspec.Spec.NumNodes

        let rec evalNode nodeId =
            if isInput cspec nodeId then
                inputs.[nodeId]
            else
                let nodeIndex = nodeId - cspec.Spec.NumInputs

                if hasValue.[nodeIndex] then
                    values.[nodeIndex]
                else
                    let offset = genomeOffset cspec nodeId
                    let functionId = genome.Genes.[offset]

                    let value =
                        if isConstant cspec functionId then
                            genome.Constants.[genome.Genes.[offset + 1]]
                        else
                            let primitive = cspec.FtbleWithConst.[functionId]

                            let primitiveInputs =
                                Array.init primitive.Arity (fun index -> evalNode genome.Genes.[offset + 1 + index])

                            primitive.F primitiveInputs

                    values.[nodeIndex] <- value
                    hasValue.[nodeIndex] <- true
                    value

        Array.init cspec.Spec.NumOutputs (fun index -> evalNode genome.Genes.[cspec.OutputOffset + index])

    /// Returns active structural genes and active ephemeral constants.
    let genomeMaskAndConstants (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        validateGenome cspec genome
        let genes = Array.create cspec.GenomeSize false
        let constants = Array.create cspec.NumCnsts false
        let visited = Array.create cspec.Spec.NumNodes false

        let rec markNode nodeId =
            if not (isInput cspec nodeId) then
                let nodeIndex = nodeId - cspec.Spec.NumInputs

                if not visited.[nodeIndex] then
                    visited.[nodeIndex] <- true
                    let offset = genomeOffset cspec nodeId
                    let functionId = genome.Genes.[offset]
                    genes.[offset] <- true

                    if isConstant cspec functionId then
                        genes.[offset + 1] <- true
                        constants.[genome.Genes.[offset + 1]] <- true
                    else
                        let primitive = cspec.FtbleWithConst.[functionId]

                        for index in 0 .. primitive.Arity - 1 do
                            let geneIndex = offset + 1 + index
                            genes.[geneIndex] <- true
                            markNode genome.Genes.[geneIndex]

        for index in 0 .. cspec.Spec.NumOutputs - 1 do
            let outputGene = cspec.OutputOffset + index
            genes.[outputGene] <- true
            markNode genome.Genes.[outputGene]

        genes, constants

    let genomeMask cspec genome =
        genomeMaskAndConstants cspec genome |> fst

    let activeGenes (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        let mask = genomeMask cspec genome
        Array.init cspec.Spec.NumNodes (fun nodeIndex -> mask.[nodeIndex * cspec.NodeLen])

    type Call<'a> =
        { Id: int
          Func: Func<'a>
          mutable Refs: Node<'a>[] }

    and Node<'a> =
        | Const of 'a
        | Fun of Call<'a>
        | Input of int
        | Out of int * Node<'a>

    let callGraph (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        let active = activeGenes cspec genome

        let nodes =
            active
            |> Array.mapi (fun index isActive -> index, isActive)
            |> Array.choose (fun (nodeIndex, isActive) ->
                if not isActive then
                    None
                else
                    let nodeId = nodeIndex + cspec.Spec.NumInputs
                    let offset = genomeOffset cspec nodeId
                    let functionId = genome.Genes.[offset]

                    if isConstant cspec functionId then
                        Some(nodeId, Const genome.Constants.[genome.Genes.[offset + 1]])
                    else
                        Some(
                            nodeId,
                            Fun
                                { Id = nodeId
                                  Func = cspec.FtbleWithConst.[functionId]
                                  Refs = [||] }
                        ))
            |> Map.ofArray

        let calls =
            nodes
            |> Map.toArray
            |> Array.choose (fun (nodeId, node) ->
                match node with
                | Fun call ->
                    let offset = genomeOffset cspec nodeId

                    call.Refs <-
                        Array.init call.Func.Arity (fun index ->
                            let source = genome.Genes.[offset + 1 + index]

                            if isInput cspec source then
                                Input source
                            else
                                nodes.[source])

                    Some(Fun call)
                | _ -> None)

        let outputs =
            Array.init cspec.Spec.NumOutputs (fun outputIndex ->
                let source = genome.Genes.[cspec.OutputOffset + outputIndex]

                if isInput cspec source then
                    Out(outputIndex, Input source)
                else
                    Out(outputIndex, nodes.[source]))

        Array.append calls outputs

    let printGenome (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        let graph = callGraph cspec genome
        let builder = StringBuilder()
        let append value = builder.Append(value: string) |> ignore

        let printNode =
            function
            | Input index -> append $"input[{index}]"
            | Fun call -> append $"n{call.Id}"
            | Const value -> append (string value)
            | Out _ -> ()

        for node in graph do
            match node with
            | Fun call ->
                append $"let n{call.Id} = {call.Func.Desc} "

                call.Refs
                |> Array.iter (fun reference ->
                    printNode reference
                    append " ")

                builder.AppendLine() |> ignore
            | Out(index, reference) ->
                append $"o{index} = "
                printNode reference
                builder.AppendLine() |> ignore
            | _ -> ()

        builder.ToString()

    type private MutationLocus =
        | Structural of int
        | ConstantValue of int

    let private allLoci (genome: Genome<'a>) =
        Array.append (Array.init genome.Genes.Length Structural) (Array.init genome.Constants.Length ConstantValue)

    let private chooseDifferent (rng: RandomSource) current (candidates: int[]) =
        let alternatives = candidates |> Array.filter ((<>) current)

        if alternatives.Length = 0 then
            None
        else
            Some alternatives.[rng.NextInt alternatives.Length]

    let private tryMutateConstant (rng: RandomSource) (cspec: CompiledSpec<'a>) (genome: Genome<'a>) index =
        match cspec.Spec.Constants with
        | None -> false
        | Some constants ->
            let previous = genome.Constants.[index]
            let mutable changed = false
            let mutable attempts = 0

            while not changed && attempts < 16 do
                let candidate = constants.Evolve rng previous

                if not (constants.Equals previous candidate) then
                    genome.Constants.[index] <- candidate
                    changed <- true

                attempts <- attempts + 1

            changed

    let private tryMutateStructural (rng: RandomSource) (cspec: CompiledSpec<'a>) (genome: Genome<'a>) index =
        if isOutputGene cspec index then
            match chooseDifferent rng genome.Genes.[index] [| 0 .. cspec.RefSize - 1 |] with
            | None -> false
            | Some source ->
                genome.Genes.[index] <- source
                true
        elif isFunctionGene cspec index then
            match chooseDifferent rng genome.Genes.[index] [| 0 .. cspec.FtbleWithConst.Length - 1 |] with
            | None -> false
            | Some functionId ->
                genome.Genes.[index] <- functionId
                let nodeId = nodeIdForGene cspec index
                let legalSources = connectionSources cspec nodeId

                for localIndex in 1 .. cspec.NodeLen - 1 do
                    let geneIndex = index + localIndex

                    if isConstant cspec functionId && localIndex = 1 then
                        genome.Genes.[geneIndex] <- rng.NextInt cspec.NumCnsts
                    elif not (contains genome.Genes.[geneIndex] legalSources) then
                        genome.Genes.[geneIndex] <- randomSource rng legalSources

                true
        else
            let nodeId = nodeIdForGene cspec index
            let offset = genomeOffset cspec nodeId
            let functionId = genome.Genes.[offset]
            let localIndex = index - offset

            if isConstant cspec functionId && localIndex = 1 then
                match chooseDifferent rng genome.Genes.[index] [| 0 .. cspec.NumCnsts - 1 |] with
                | None -> false
                | Some constantIndex ->
                    genome.Genes.[index] <- constantIndex
                    true
            else
                match chooseDifferent rng genome.Genes.[index] (connectionSources cspec nodeId) with
                | None -> false
                | Some source ->
                    genome.Genes.[index] <- source
                    true

    let private tryMutateLocus rng cspec genome =
        function
        | Structural index -> tryMutateStructural rng cspec genome index
        | ConstantValue index -> tryMutateConstant rng cspec genome index

    let private regenerateNode (rng: RandomSource) (cspec: CompiledSpec<'a>) (genome: Genome<'a>) nodeIndex =
        let nodeId = cspec.Spec.NumInputs + nodeIndex
        let offset = genomeOffset cspec nodeId
        let before = Array.sub genome.Genes offset cspec.NodeLen
        let legalSources = connectionSources cspec nodeId
        let mutable changed = false
        let mutable attempts = 0

        while not changed && attempts < 16 do
            let functionId = rng.NextInt cspec.FtbleWithConst.Length
            genome.Genes.[offset] <- functionId

            for localIndex in 1 .. cspec.NodeLen - 1 do
                genome.Genes.[offset + localIndex] <-
                    if isConstant cspec functionId && localIndex = 1 then
                        rng.NextInt cspec.NumCnsts
                    else
                        randomSource rng legalSources

            changed <-
                before
                |> Array.mapi (fun index value -> value <> genome.Genes.[offset + index])
                |> Array.exists id

            attempts <- attempts + 1

        changed

    /// Mutates a copy of the supplied genome. Point rate is a per-locus probability.
    let mutate (rng: RandomSource) (policy: MutationPolicy) (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        validateGenome cspec genome
        let child = copyGenome genome
        let loci = allLoci child

        match policy with
        | Point rate ->
            Sampling.requireProbability (nameof rate) rate

            for locus in loci do
                if rng.NextDouble() < rate then
                    tryMutateLocus rng cspec child locus |> ignore

            child
        | SingleActive ->
            let activeGenes, activeConstants = genomeMaskAndConstants cspec genome

            let isActive =
                function
                | Structural index -> activeGenes.[index]
                | ConstantValue index -> activeConstants.[index]

            let mutable changedActive = false
            let mutable attempts = 0
            let limit = max 16 (loci.Length * 4)

            while not changedActive && attempts < limit do
                let locus = loci.[rng.NextInt loci.Length]

                if tryMutateLocus rng cspec child locus && isActive locus then
                    changedActive <- true

                attempts <- attempts + 1

            if not changedActive then
                let activeLoci = loci |> Array.filter isActive
                Sampling.shuffleInPlace rng activeLoci

                for locus in activeLoci do
                    if not changedActive && tryMutateLocus rng cspec child locus then
                        changedActive <- true

            if not changedActive then
                invalidOp "The genome has no mutable active locus."

            child
        | WholeNode rate ->
            Sampling.requireProbability (nameof rate) rate

            for nodeIndex in 0 .. cspec.Spec.NumNodes - 1 do
                if rng.NextDouble() < rate then
                    regenerateNode rng cspec child nodeIndex |> ignore

            for outputIndex in cspec.OutputOffset .. cspec.GenomeSize - 1 do
                if rng.NextDouble() < rate then
                    tryMutateStructural rng cspec child outputIndex |> ignore

            for constantIndex in 0 .. child.Constants.Length - 1 do
                if rng.NextDouble() < rate then
                    tryMutateConstant rng cspec child constantIndex |> ignore

            child

    let private nodeOnePoint (rng: RandomSource) (cspec: CompiledSpec<'a>) (left: Genome<'a>) (right: Genome<'a>) =
        let child = copyGenome left

        if cspec.Spec.NumNodes > 1 then
            let cut = rng.NextInt(1, cspec.Spec.NumNodes)
            let start = cut * cspec.NodeLen
            Array.Copy(right.Genes, start, child.Genes, start, cspec.OutputOffset - start)

        if rng.NextDouble() < 0.5 then
            Array.Copy(right.Genes, cspec.OutputOffset, child.Genes, cspec.OutputOffset, cspec.Spec.NumOutputs)

        if child.Constants.Length > 0 && rng.NextDouble() < 0.5 then
            Array.Copy(right.Constants, child.Constants, child.Constants.Length)

        child

    let private subgraph (rng: RandomSource) (cspec: CompiledSpec<'a>) (left: Genome<'a>) (right: Genome<'a>) =
        let active = activeGenes cspec right

        let candidates =
            active
            |> Array.mapi (fun nodeIndex isActive -> nodeIndex, isActive)
            |> Array.choose (fun (nodeIndex, isActive) -> if isActive then Some nodeIndex else None)

        if candidates.Length = 0 then
            nodeOnePoint rng cspec left right
        else
            let root = candidates.[rng.NextInt candidates.Length] + cspec.Spec.NumInputs
            let included = Array.create cspec.Spec.NumNodes false

            let rec includeNode nodeId =
                if not (isInput cspec nodeId) then
                    let nodeIndex = nodeId - cspec.Spec.NumInputs

                    if not included.[nodeIndex] then
                        included.[nodeIndex] <- true
                        let offset = genomeOffset cspec nodeId
                        let functionId = right.Genes.[offset]

                        if not (isConstant cspec functionId) then
                            let primitive = cspec.FtbleWithConst.[functionId]

                            for inputIndex in 0 .. primitive.Arity - 1 do
                                includeNode right.Genes.[offset + 1 + inputIndex]

            includeNode root

            let child = copyGenome left

            for nodeIndex in 0 .. cspec.Spec.NumNodes - 1 do
                if included.[nodeIndex] then
                    let offset = nodeIndex * cspec.NodeLen
                    Array.Copy(right.Genes, offset, child.Genes, offset, cspec.NodeLen)

            child.Genes.[cspec.OutputOffset + rng.NextInt cspec.Spec.NumOutputs] <- root

            if child.Constants.Length > 0 then
                Array.Copy(right.Constants, child.Constants, child.Constants.Length)

            child

    /// Produces one child from two compatible parents. Node blocks are never split.
    let crossover
        (rng: RandomSource)
        (policy: CrossoverPolicy)
        (cspec: CompiledSpec<'a>)
        (left: Genome<'a>)
        (right: Genome<'a>)
        =
        validateGenome cspec left
        validateGenome cspec right

        match policy with
        | MutationOnly -> copyGenome left
        | NodeOnePoint probability ->
            Sampling.requireProbability (nameof probability) probability

            if rng.NextDouble() < probability then
                nodeOnePoint rng cspec left right
            else
                copyGenome left
        | Subgraph probability ->
            Sampling.requireProbability (nameof probability) probability

            if rng.NextDouble() < probability then
                subgraph rng cspec left right
            else
                copyGenome left

    let dumpGenome (genome: Genome<'a>) =
        sprintf
            "{ Genes = [|%s|]; Constants = [|%s|] }"
            (String.Join("; ", genome.Genes))
            (String.Join("; ", genome.Constants |> Array.map string))

    let writeGenome _ (genome: Genome<'a>) (writer: StreamWriter) = writer.WriteLine(dumpGenome genome)
