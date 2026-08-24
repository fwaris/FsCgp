namespace FsCgp.Guided

open System
open FsCgp
open FsCgp.CgpBase

/// A stable, application-provided name for a CGP input.
type NamedInput = { Key: string; Description: string }

/// A safe textual representation for constants in semantic proposals.
type ConstantCodec<'a> =
    { Encode: 'a -> string
      TryDecode: string -> Result<'a, string> }

/// An input, a previously declared node, or a literal constant.
type SemanticArgument =
    | Input of key: string
    | Node of id: string
    | Literal of value: string

/// One named primitive invocation in a proposed program.
type SemanticNode =
    { Id: string
      Function: string
      Arguments: SemanticArgument list }

/// A compact, typed program proposal. Nodes must be listed in dependency order.
type SemanticProgram =
    { Id: string
      ParentIds: string list
      Rationale: string
      Nodes: SemanticNode list
      Outputs: SemanticArgument list }

/// Reasons a semantic proposal could not be represented by the supplied CGP specification.
type SemanticCompileError =
    | InputCountMismatch of expected: int * actual: int
    | EmptyInputKey
    | DuplicateInputKey of string
    | EmptyNodeId
    | DuplicateNodeId of string
    | ReservedFunctionName of string
    | UnknownFunction of string
    | WrongArity of nodeId: string * functionName: string * expected: int * actual: int
    | UnknownInput of nodeId: string * inputKey: string
    | UnknownNode of nodeId: string * referencedNodeId: string
    | WrongOutputCount of expected: int * actual: int
    | ConstantsNotSupported of value: string
    | InvalidConstant of value: string * reason: string
    | TooManyConstants of maximum: int * actual: int
    | ProgramTooLarge of maximumNodes: int * actualNodes: int
    | InvalidDonorGenome of string
    | InvalidCompiledGenome of string

module SemanticProgram =
    let empty id =
        { Id = id
          ParentIds = []
          Rationale = ""
          Nodes = []
          Outputs = [] }

    let private distinctInOrder values =
        let rec loop seen remaining result =
            match remaining with
            | [] -> List.rev result
            | head :: tail when Set.contains head seen -> loop seen tail result
            | head :: tail -> loop (Set.add head seen) tail (head :: result)

        loop Set.empty values []

    let literals program =
        let nodeLiterals =
            program.Nodes
            |> List.collect (fun node ->
                node.Arguments
                |> List.choose (function
                    | Literal value -> Some value
                    | _ -> None))

        let outputLiterals =
            program.Outputs
            |> List.choose (function
                | Literal value -> Some value
                | _ -> None)

        distinctInOrder (nodeLiterals @ outputLiterals)

    /// Provides a compact, deterministic textual form suitable for proposal prompts and audit records.
    let render program =
        let renderArgument =
            function
            | Input key -> $"input:{key}"
            | Node id -> $"node:{id}"
            | Literal value -> $"literal:{value}"

        let renderNode node =
            let arguments = node.Arguments |> List.map renderArgument |> String.concat ", "
            $"{node.Id} = {node.Function}({arguments})"

        let outputs = program.Outputs |> List.map renderArgument |> String.concat ", "

        [ yield! program.Nodes |> List.map renderNode; yield $"outputs = [{outputs}]" ]
        |> String.concat Environment.NewLine

module SemanticCompiler =
    let private duplicateValues values =
        values
        |> List.countBy id
        |> List.choose (fun (value, count) -> if count > 1 then Some value else None)

    let private argumentErrors nodeId inputs previous argument =
        match argument with
        | Input key when Map.containsKey key inputs -> []
        | Input key -> [ UnknownInput(nodeId, key) ]
        | Node id when Set.contains id previous -> []
        | Node id -> [ UnknownNode(nodeId, id) ]
        | Literal _ -> []

    let private validateNodes cspec inputs program =
        let functions =
            cspec.FtbleWithConst
            |> Array.mapi (fun index primitive -> primitive.Key, (index, primitive))
            |> Array.toList
            |> Map.ofList

        let rec loop previous nodes =
            match nodes with
            | [] -> []
            | node :: tail ->
                let functionErrors =
                    match Map.tryFind node.Function functions with
                    | Some(_, primitive) when node.Function = "const" -> [ ReservedFunctionName node.Function ]
                    | Some(_, primitive) when primitive.Arity <> node.Arguments.Length ->
                        [ WrongArity(node.Id, node.Function, primitive.Arity, node.Arguments.Length) ]
                    | Some _ -> []
                    | None -> [ UnknownFunction node.Function ]

                let referenceErrors =
                    node.Arguments |> List.collect (argumentErrors node.Id inputs previous)

                functionErrors @ referenceErrors @ loop (Set.add node.Id previous) tail

        loop Set.empty program.Nodes

    let private tryDecodeConstants codec values =
        let rec loop decoded remaining =
            match remaining with
            | [] -> Ok(List.rev decoded)
            | value :: tail ->
                match codec.TryDecode value with
                | Ok parsed -> loop ((value, parsed) :: decoded) tail
                | Error reason -> Error(InvalidConstant(value, reason))

        loop [] values

    let private validateDonor cspec donor =
        try
            validateGenome cspec donor
            Ok()
        with :? ArgumentException as error ->
            Error(InvalidDonorGenome error.Message)

    /// Compiles a named, topologically ordered semantic program to an ordinary CGP genome.
    /// A donor genome supplies harmless inactive loci and spare constants; all outputs and
    /// generated nodes are overwritten and the result is validated before it is returned.
    let compile
        (cspec: CompiledSpec<'a>)
        (inputs: NamedInput array)
        (constantCodec: ConstantCodec<'a> option)
        (donor: Genome<'a>)
        (program: SemanticProgram)
        : Result<Genome<'a>, SemanticCompileError list> =

        let inputValues = if isNull inputs then [] else inputs |> Array.toList

        let inputErrors =
            [ if inputValues.Length <> cspec.Spec.NumInputs then
                  yield InputCountMismatch(cspec.Spec.NumInputs, inputValues.Length)

              if inputValues |> List.exists (fun input -> String.IsNullOrWhiteSpace input.Key) then
                  yield EmptyInputKey

              yield!
                  inputValues
                  |> List.map (fun input -> input.Key)
                  |> duplicateValues
                  |> List.map DuplicateInputKey ]

        let nodeErrors =
            [ if program.Nodes |> List.exists (fun node -> String.IsNullOrWhiteSpace node.Id) then
                  yield EmptyNodeId

              yield!
                  program.Nodes
                  |> List.map (fun node -> node.Id)
                  |> duplicateValues
                  |> List.map DuplicateNodeId ]

        let inputMap =
            inputValues |> List.mapi (fun index input -> input.Key, index) |> Map.ofList

        let structureErrors = validateNodes cspec inputMap program

        let outputErrors =
            if program.Outputs.Length = cspec.Spec.NumOutputs then
                []
            else
                [ WrongOutputCount(cspec.Spec.NumOutputs, program.Outputs.Length) ]

        let literalValues = SemanticProgram.literals program

        let constantCapabilityErrors =
            match literalValues, constantCodec, cspec.FConstIdx with
            | [], _, _ -> []
            | _, None, _ -> literalValues |> List.map ConstantsNotSupported
            | _, _, None -> literalValues |> List.map ConstantsNotSupported
            | _, Some _, Some _ when literalValues.Length > cspec.NumCnsts ->
                [ TooManyConstants(cspec.NumCnsts, literalValues.Length) ]
            | _ -> []

        let totalNodes = literalValues.Length + program.Nodes.Length

        let capacityErrors =
            let maximumNodes = min cspec.Spec.NumNodes (cspec.EffectiveBackLevel + 1)

            if totalNodes > maximumNodes then
                [ ProgramTooLarge(maximumNodes, totalNodes) ]
            else
                []

        let errors =
            inputErrors
            @ nodeErrors
            @ structureErrors
            @ outputErrors
            @ constantCapabilityErrors
            @ capacityErrors

        match errors with
        | _ :: _ -> Error errors
        | [] ->
            match validateDonor cspec donor with
            | Error error -> Error [ error ]
            | Ok() ->
                let decodedConstants =
                    match literalValues, constantCodec with
                    | [], _ -> Ok []
                    | _, Some codec -> tryDecodeConstants codec literalValues
                    | _ -> Error(ConstantsNotSupported "")

                match decodedConstants with
                | Error error -> Error [ error ]
                | Ok values ->
                    let startNodeIndex = cspec.Spec.NumNodes - totalNodes

                    let literalSources =
                        literalValues
                        |> List.mapi (fun index value -> value, cspec.Spec.NumInputs + startNodeIndex + index)
                        |> Map.ofList

                    let nodeSources =
                        program.Nodes
                        |> List.mapi (fun index node ->
                            node.Id, cspec.Spec.NumInputs + startNodeIndex + literalValues.Length + index)
                        |> Map.ofList

                    let resolveArgument argument =
                        match argument with
                        | Input key -> Map.find key inputMap
                        | Node id -> Map.find id nodeSources
                        | Literal value -> Map.find value literalSources

                    let genes = genomeGenes donor
                    let constants = genomeConstants donor

                    values |> List.iteri (fun index (_, value) -> constants.[index] <- value)

                    let writeNode (nodeId: int) (functionId: int) (sources: int[]) =
                        let offset = genomeOffset cspec nodeId
                        genes.[offset] <- functionId

                        for argumentIndex in 0 .. cspec.NodeLen - 2 do
                            genes.[offset + 1 + argumentIndex] <-
                                if argumentIndex < sources.Length then
                                    sources.[argumentIndex]
                                else
                                    0

                    match cspec.FConstIdx with
                    | Some constantFunction ->
                        literalValues
                        |> List.iteri (fun index _ ->
                            let nodeId = cspec.Spec.NumInputs + startNodeIndex + index
                            writeNode nodeId constantFunction [| index |])
                    | None -> ()

                    let functions =
                        cspec.FtbleWithConst
                        |> Array.mapi (fun index primitive -> primitive.Key, index)
                        |> Map.ofArray

                    program.Nodes
                    |> List.iter (fun node ->
                        let nodeId = Map.find node.Id nodeSources
                        let functionId = Map.find node.Function functions
                        let sources = node.Arguments |> List.map resolveArgument |> List.toArray
                        writeNode nodeId functionId sources)

                    program.Outputs
                    |> List.iteri (fun outputIndex output ->
                        genes.[cspec.OutputOffset + outputIndex] <- resolveArgument output)

                    match tryCreateGenome cspec genes constants with
                    | Ok genome -> Ok genome
                    | Error message -> Error [ InvalidCompiledGenome message ]
