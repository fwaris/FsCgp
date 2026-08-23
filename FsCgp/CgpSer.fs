namespace FsCgp

open System
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open FsCgp.CgpBase

/// JSON checkpoint support. The serialized form deliberately contains only
/// structural data: functions and constant behaviour always come from the
/// caller-supplied specification, which is checked by a stable fingerprint.
module CgpSer =
    [<CLIMutable>]
    type GenomeDto<'a> = { Genes: int[]; Constants: 'a[] }

    [<CLIMutable>]
    type IndividualDto<'a> =
        { Genome: GenomeDto<'a>
          Loss: float
          Complexity: int }

    [<CLIMutable>]
    type CheckpointDto<'a> =
        { SchemaVersion: int
          SpecFingerprint: string
          Generation: int
          RandomState: uint64
          Population: IndividualDto<'a>[] }

    let private schemaVersion = 1

    let private jsonOptions =
        JsonSerializerOptions(WriteIndented = true, PropertyNameCaseInsensitive = false)

    /// Fingerprints the topology and function identities, not executable code.
    /// A primitive key or arity change therefore prevents an unsafe resume.
    let specFingerprint (cspec: CompiledSpec<'a>) =
        let spec = cspec.Spec

        let constants =
            spec.Constants
            |> Option.map (fun value -> value.NumConstants)
            |> Option.defaultValue 0

        let primitives =
            spec.FunctionTable
            |> Array.map (fun primitive -> $"{primitive.Key}:{primitive.Arity}")
            |> String.concat "|"

        let definition =
            String.Join(
                "\n",
                [ string spec.NumInputs
                  string spec.NumOutputs
                  string spec.NumNodes
                  string spec.BackLevel
                  string constants
                  primitives ]
            )

        use sha = SHA256.Create()
        sha.ComputeHash(Encoding.UTF8.GetBytes definition) |> Convert.ToHexString

    let private asDto (checkpoint: RunCheckpoint<'a>) : CheckpointDto<'a> =
        { SchemaVersion = checkpoint.SchemaVersion
          SpecFingerprint = checkpoint.SpecFingerprint
          Generation = checkpoint.Generation
          RandomState = checkpoint.RandomState
          Population =
            checkpoint.Population
            |> Array.map (fun individual ->
                { Genome =
                    { Genes = Array.copy individual.Genome.Genes
                      Constants = Array.copy individual.Genome.Constants }
                  Loss = individual.Loss
                  Complexity = individual.Complexity }) }

    let private fromDto (dto: CheckpointDto<'a>) : Result<RunCheckpoint<'a>, string> =
        if isNull (box dto) then
            Error "The checkpoint document was empty."
        elif isNull dto.Population then
            Error "The checkpoint population was missing."
        elif
            dto.Population
            |> Array.exists (fun individual -> isNull (box individual) || isNull (box individual.Genome))
        then
            Error "The checkpoint contains an invalid individual."
        else
            Ok
                { SchemaVersion = dto.SchemaVersion
                  SpecFingerprint = dto.SpecFingerprint
                  Generation = dto.Generation
                  RandomState = dto.RandomState
                  Population =
                    dto.Population
                    |> Array.map (fun individual ->
                        { Genome =
                            { Genes = individual.Genome.Genes
                              Constants = individual.Genome.Constants }
                          Loss = individual.Loss
                          Complexity = individual.Complexity }) }

    let private validateCheckpoint (cspec: CompiledSpec<'a>) (checkpoint: RunCheckpoint<'a>) =
        if checkpoint.SchemaVersion <> schemaVersion then
            Error $"Unsupported checkpoint schema version {checkpoint.SchemaVersion}."
        elif not (String.Equals(checkpoint.SpecFingerprint, specFingerprint cspec, StringComparison.Ordinal)) then
            Error "Checkpoint does not match the supplied CGP specification."
        elif checkpoint.Generation < 0 then
            Error "Checkpoint generation cannot be negative."
        elif isNull checkpoint.Population || checkpoint.Population.Length = 0 then
            Error "Checkpoint population cannot be empty."
        else
            try
                checkpoint.Population
                |> Array.iter (fun individual ->
                    if isNull (box individual) then
                        invalidArg (nameof checkpoint) "Checkpoint contains a null individual."

                    if Double.IsNaN individual.Loss || Double.IsInfinity individual.Loss then
                        invalidArg (nameof checkpoint) "Checkpoint contains a non-finite loss."

                    if individual.Complexity < 0 then
                        invalidArg (nameof checkpoint) "Checkpoint contains a negative complexity."

                    validateGenome cspec individual.Genome)

                Ok checkpoint
            with error ->
                Error error.Message

    let private deserialize<'a> (reader: TextReader) =
        try
            let text = reader.ReadToEnd()

            if String.IsNullOrWhiteSpace text then
                Error "The checkpoint document was empty."
            else
                JsonSerializer.Deserialize<CheckpointDto<'a>>(text, jsonOptions) |> fromDto
        with error ->
            Error $"Invalid checkpoint JSON: {error.Message}"

    /// Produces a validated checkpoint from a completed or cancelled run.
    let checkpointFromResult (cspec: CompiledSpec<'a>) (result: RunResult<'a>) : RunCheckpoint<'a> =
        { SchemaVersion = schemaVersion
          SpecFingerprint = specFingerprint cspec
          Generation = result.Generations
          RandomState = result.RandomState
          Population =
            result.Population
            |> Array.map (fun (individual: Individual<'a>) ->
                { Genome = copyGenome individual.Genome
                  Loss = individual.Loss
                  Complexity = individual.Complexity }) }

    /// Writes a full population checkpoint in JSON format.
    let saveCheckpoint (writer: TextWriter) (cspec: CompiledSpec<'a>) (checkpoint: RunCheckpoint<'a>) =
        match validateCheckpoint cspec checkpoint with
        | Error message -> invalidArg (nameof checkpoint) message
        | Ok validCheckpoint -> writer.Write(JsonSerializer.Serialize(asDto validCheckpoint, jsonOptions))

    /// Reads and validates a full population checkpoint in JSON format.
    let loadCheckpoint<'a> (reader: TextReader) (cspec: CompiledSpec<'a>) =
        deserialize<'a> reader |> Result.bind (validateCheckpoint cspec)

    /// Saves one genome as a one-member checkpoint. This is useful for
    /// inspection or for supplying a later InitialGenome.
    let saveGenome (writer: TextWriter) (cspec: CompiledSpec<'a>) (genome: Genome<'a>) =
        validateGenome cspec genome

        let checkpoint: RunCheckpoint<'a> =
            { SchemaVersion = schemaVersion
              SpecFingerprint = specFingerprint cspec
              Generation = 0
              RandomState = 0UL
              Population =
                [| { Genome = copyGenome genome
                     Loss = 0.0
                     Complexity = 0 } |] }

        saveCheckpoint writer cspec checkpoint

    /// Loads one genome, checking that it was made for the supplied topology.
    let loadGenome<'a> (reader: TextReader) (cspec: CompiledSpec<'a>) =
        loadCheckpoint<'a> reader cspec
        |> Result.bind (fun checkpoint ->
            if checkpoint.Population.Length <> 1 then
                Error "Expected a single-genome checkpoint."
            else
                Ok(copyGenome checkpoint.Population.[0].Genome))

    let saveCheckpointTo path cspec checkpoint =
        use writer = File.CreateText path
        saveCheckpoint writer cspec checkpoint

    let loadCheckpointFrom<'a> path cspec =
        use reader = File.OpenText path
        loadCheckpoint<'a> reader cspec

    let saveGenomeTo path cspec genome =
        use writer = File.CreateText path
        saveGenome writer cspec genome

    let loadGenomeFrom<'a> path cspec =
        use reader = File.OpenText path
        loadGenome<'a> reader cspec
