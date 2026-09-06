namespace FsCgp

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Threading
open FsCgp.CgpBase

/// A versioned, deterministic encoding. Equal bytes must mean interchangeable values.
type StableValueCodec<'a> =
    { Fingerprint: string
      EncodeBytes: 'a -> byte[] }

module StableValueCodec =
    /// Exact IEEE-754 encoding, preserving signed zero and NaN payloads.
    let float64: StableValueCodec<float> =
        { Fingerprint = "ieee754-binary64-little-endian-v1"
          EncodeBytes =
            fun value ->
                let bits = uint64 (BitConverter.DoubleToInt64Bits value)
                Array.init 8 (fun index -> byte (bits >>> (8 * index))) }

module private CacheEncoding =
    let hash (bytes: byte[]) =
        SHA256.HashData bytes |> Convert.ToHexString

    let writeText (writer: BinaryWriter) (value: string) =
        if String.IsNullOrWhiteSpace value then
            invalidArg (nameof value) "Fingerprint identifiers cannot be empty."

        writer.Write value

    let serialize (write: BinaryWriter -> unit) =
        use stream = new MemoryStream()
        use writer = new BinaryWriter(stream, Encoding.UTF8, true)
        write writer
        writer.Flush()
        stream.ToArray()

    let validHash (value: string) =
        not (isNull value)
        && value.Length = 64
        && value |> Seq.forall (fun c -> (c >= '0' && c <= '9') || (c >= 'A' && c <= 'F'))

module ActiveGraph =
    /// Fingerprints the executable ordered-output DAG, including sharing and exact
    /// active constants. Primitive executable semantics belong in the cache context.
    /// No algebraic simplification or commutative reordering is performed.
    let fingerprint (codec: StableValueCodec<'a>) (cspec: CompiledSpec<'a>) (genome: Genome<'a>) : string =
        validateGenome cspec genome

        CacheEncoding.serialize (fun writer ->
            writer.Write "fscgp-active-dag-v1"
            CacheEncoding.writeText writer codec.Fingerprint
            writer.Write cspec.Spec.NumInputs
            writer.Write cspec.Spec.NumOutputs
            let visited = Dictionary<int, int>()

            let rec writeNode source =
                if isInput cspec source then
                    writer.Write 0uy
                    writer.Write source
                else
                    match visited.TryGetValue source with
                    | true, canonicalId ->
                        writer.Write 1uy
                        writer.Write canonicalId
                    | false, _ ->
                        let canonicalId = visited.Count
                        visited.Add(source, canonicalId)
                        writer.Write 2uy
                        writer.Write canonicalId
                        let offset = genomeOffset cspec source
                        let functionId = genome.Genes.[offset]

                        if isConstant cspec functionId then
                            writer.Write 0uy
                            let encoded = codec.EncodeBytes genome.Constants.[genome.Genes.[offset + 1]]

                            if isNull encoded then
                                invalidArg (nameof codec) "A stable codec returned null."

                            writer.Write encoded.Length
                            writer.Write encoded
                        else
                            writer.Write 1uy
                            let primitive = cspec.FtbleWithConst.[functionId]
                            writer.Write primitive.Key
                            writer.Write primitive.Arity

                            for argument in 0 .. primitive.Arity - 1 do
                                writeNode genome.Genes.[offset + 1 + argument]

            for output in 0 .. cspec.Spec.NumOutputs - 1 do
                writeNode genome.Genes.[cspec.OutputOffset + output])
        |> CacheEncoding.hash

    /// Hashes actual ordered test-case values; useful when the caller has no
    /// precomputed immutable data fingerprint. This deliberately reads every value.
    let datasetFingerprint (codec: StableValueCodec<'a>) (testCases: TestCase<'a>[]) : string =
        if isNull testCases then
            invalidArg (nameof testCases) "Test cases cannot be null."

        CacheEncoding.serialize (fun writer ->
            writer.Write "fscgp-test-cases-v1"
            CacheEncoding.writeText writer codec.Fingerprint
            writer.Write testCases.Length

            for testCase in testCases do
                for vector in [| testCase.Inputs; testCase.Expected |] do
                    if isNull vector then
                        invalidArg (nameof testCases) "Test-case vectors cannot be null."

                    writer.Write vector.Length

                    for value in vector do
                        let encoded = codec.EncodeBytes value

                        if isNull encoded then
                            invalidArg (nameof codec) "A stable codec returned null."

                        writer.Write encoded.Length
                        writer.Write encoded)
        |> CacheEncoding.hash

type EvaluationCacheStatistics =
    { Hits: int64
      Misses: int64
      EvaluatorCalls: int64
      Failures: int64
      Evictions: int64
      Count: int
      InFlight: int }

[<CLIMutable>]
type EvaluationCacheEntry = { Key: string; Fitness: float }

[<CLIMutable>]
type EvaluationCacheSnapshot =
    { SchemaVersion: int
      CacheFingerprint: string
      ContentFingerprint: string
      Entries: EvaluationCacheEntry[] }

module private CacheSnapshot =
    let fingerprint (cacheFingerprint: string) (entries: EvaluationCacheEntry[]) =
        CacheEncoding.serialize (fun writer ->
            writer.Write "fscgp-evaluation-cache-snapshot-v1"
            writer.Write cacheFingerprint
            writer.Write entries.Length

            for entry in entries do
                writer.Write entry.Key
                writer.Write(BitConverter.DoubleToInt64Bits entry.Fitness))
        |> CacheEncoding.hash

    let validate (snapshot: EvaluationCacheSnapshot) : Result<unit, string> =
        if isNull (box snapshot) then
            Error "Cache snapshot is missing."
        elif snapshot.SchemaVersion <> 1 then
            Error $"Unsupported cache snapshot schema {snapshot.SchemaVersion}."
        elif not (CacheEncoding.validHash snapshot.CacheFingerprint) then
            Error "Cache fingerprint is invalid."
        elif isNull snapshot.Entries then
            Error "Cache snapshot entries are missing."
        elif
            snapshot.Entries
            |> Array.exists (fun entry ->
                isNull (box entry)
                || not (CacheEncoding.validHash entry.Key)
                || not (Double.IsFinite entry.Fitness))
        then
            Error "Cache snapshot contains an invalid key or non-finite fitness."
        elif
            (snapshot.Entries |> Array.map _.Key |> Array.distinct).Length
            <> snapshot.Entries.Length
        then
            Error "Cache snapshot contains duplicate keys."
        elif
            snapshot.ContentFingerprint
            <> fingerprint snapshot.CacheFingerprint snapshot.Entries
        then
            Error "Cache snapshot content fingerprint does not match."
        else
            Ok()

/// Opt-in memoization for deterministic, active-graph-only evaluators. All
/// primitive/fitness semantics and closed-over data must be covered by contextFingerprint.
/// datasetFingerprint must identify the exact immutable test sample on every call.
/// Cache misses retain each caller's original genome; cached closures are never shared.
type EvaluationCache<'a>
    internal
    (
        capacity: int,
        contextFingerprint: string,
        datasetFingerprint: TestCase<'a>[] -> string,
        codec: StableValueCodec<'a>,
        cspec: CompiledSpec<'a>,
        evaluate: Evaluator<'a>
    ) =

    do
        if capacity <= 0 then
            invalidArg (nameof capacity) "Cache capacity must be positive."

        if String.IsNullOrWhiteSpace contextFingerprint then
            invalidArg (nameof contextFingerprint) "An explicit evaluation context fingerprint is required."

        if String.IsNullOrWhiteSpace codec.Fingerprint then
            invalidArg (nameof codec) "A stable constant-codec fingerprint is required."

    let gate = obj ()

    let values =
        Dictionary<string, float * LinkedListNode<string>>(StringComparer.Ordinal)

    let recency = LinkedList<string>()
    let pending = Dictionary<string, Lazy<float>>(StringComparer.Ordinal)
    let mutable hits = 0L
    let mutable misses = 0L
    let mutable evaluatorCalls = 0L
    let mutable failures = 0L
    let mutable evictions = 0L

    let cacheFingerprint =
        CacheEncoding.serialize (fun writer ->
            writer.Write "fscgp-evaluation-cache-v1"
            CacheEncoding.writeText writer contextFingerprint
            CacheEncoding.writeText writer codec.Fingerprint
            writer.Write cspec.Spec.NumInputs
            writer.Write cspec.Spec.NumOutputs

            for primitive in cspec.FtbleWithConst do
                writer.Write primitive.Key
                writer.Write primitive.Arity)
        |> CacheEncoding.hash

    let addCompleted (key: string) (fitness: float) =
        if values.Count >= capacity then
            let oldest = recency.First
            values.Remove oldest.Value |> ignore
            recency.RemoveFirst()
            evictions <- evictions + 1L

        let node = recency.AddLast key
        values.Add(key, (fitness, node))

    let evaluateCached testCases genome =
        let graphFingerprint = ActiveGraph.fingerprint codec cspec genome
        let dataFingerprint = datasetFingerprint testCases

        if String.IsNullOrWhiteSpace dataFingerprint then
            invalidArg (nameof datasetFingerprint) "The dataset fingerprint cannot be empty."

        let key =
            CacheEncoding.serialize (fun writer ->
                writer.Write cacheFingerprint
                writer.Write dataFingerprint
                writer.Write graphFingerprint)
            |> CacheEncoding.hash

        let work =
            lock gate (fun () ->
                match values.TryGetValue key with
                | true, (fitness, node) ->
                    hits <- hits + 1L
                    recency.Remove node
                    recency.AddLast node
                    Choice1Of2 fitness
                | false, _ ->
                    match pending.TryGetValue key with
                    | true, evaluation ->
                        hits <- hits + 1L
                        Choice2Of2 evaluation
                    | false, _ ->
                        misses <- misses + 1L

                        let evaluation =
                            Lazy<float>(
                                (fun () ->
                                    lock gate (fun () -> evaluatorCalls <- evaluatorCalls + 1L)

                                    try
                                        let fitness = evaluate testCases genome

                                        if not (Double.IsFinite fitness) then
                                            invalidOp "The cached evaluator returned non-finite fitness."

                                        fitness
                                    with _ ->
                                        lock gate (fun () -> failures <- failures + 1L)
                                        reraise ()),
                                LazyThreadSafetyMode.ExecutionAndPublication
                            )

                        pending.Add(key, evaluation)
                        Choice2Of2 evaluation)

        match work with
        | Choice1Of2 fitness -> fitness
        | Choice2Of2 evaluation ->
            try
                let fitness = evaluation.Value

                lock gate (fun () ->
                    match pending.TryGetValue key with
                    | true, current when obj.ReferenceEquals(current, evaluation) ->
                        pending.Remove key |> ignore
                        addCompleted key fitness
                    | _ -> ())

                fitness
            with _ ->
                lock gate (fun () ->
                    match pending.TryGetValue key with
                    | true, current when obj.ReferenceEquals(current, evaluation) -> pending.Remove key |> ignore
                    | _ -> ())

                reraise ()

    member _.Evaluator: Evaluator<'a> = evaluateCached

    member _.Statistics: EvaluationCacheStatistics =
        lock gate (fun () ->
            { Hits = hits
              Misses = misses
              EvaluatorCalls = evaluatorCalls
              Failures = failures
              Evictions = evictions
              Count = values.Count
              InFlight = pending.Count })

    /// Snapshots include completed entries in LRU order. Pending evaluations are excluded.
    member _.Snapshot() : EvaluationCacheSnapshot =
        lock gate (fun () ->
            let entries =
                recency
                |> Seq.map (fun key ->
                    { Key = key
                      Fitness = fst values.[key] })
                |> Seq.toArray

            { SchemaVersion = 1
              CacheFingerprint = cacheFingerprint
              ContentFingerprint = CacheSnapshot.fingerprint cacheFingerprint entries
              Entries = entries })

    /// Restore is all-or-nothing and allowed only into an empty, idle cache.
    member _.Restore(snapshot: EvaluationCacheSnapshot) : Result<unit, string> =
        match CacheSnapshot.validate snapshot with
        | Error message -> Error message
        | Ok() when snapshot.CacheFingerprint <> cacheFingerprint ->
            Error "Cache snapshot evaluation context does not match."
        | Ok() when snapshot.Entries.Length > capacity -> Error "Cache snapshot exceeds the configured capacity."
        | Ok() ->
            lock gate (fun () ->
                if values.Count <> 0 || pending.Count <> 0 then
                    Error "Cache restore requires an empty, idle cache."
                else
                    for entry in snapshot.Entries do
                        addCompleted entry.Key entry.Fitness

                    Ok())

module EvaluationCache =
    let create
        (capacity: int)
        (contextFingerprint: string)
        (datasetFingerprint: TestCase<'a>[] -> string)
        (codec: StableValueCodec<'a>)
        (cspec: CompiledSpec<'a>)
        (evaluator: Evaluator<'a>)
        : EvaluationCache<'a> =
        EvaluationCache<'a>(capacity, contextFingerprint, datasetFingerprint, codec, cspec, evaluator)

    let createFloat
        (capacity: int)
        (contextFingerprint: string)
        (datasetFingerprint: TestCase<float>[] -> string)
        (cspec: CompiledSpec<float>)
        (evaluator: Evaluator<float>)
        : EvaluationCache<float> =
        create capacity contextFingerprint datasetFingerprint StableValueCodec.float64 cspec evaluator

    let saveSnapshot (writer: TextWriter) (snapshot: EvaluationCacheSnapshot) : unit =
        match CacheSnapshot.validate snapshot with
        | Error message -> invalidArg (nameof snapshot) message
        | Ok() -> writer.Write(JsonSerializer.Serialize snapshot)

    let loadSnapshot (reader: TextReader) : Result<EvaluationCacheSnapshot, string> =
        try
            let snapshot =
                JsonSerializer.Deserialize<EvaluationCacheSnapshot>(reader.ReadToEnd())

            CacheSnapshot.validate snapshot |> Result.map (fun () -> snapshot)
        with error ->
            Error $"Invalid cache snapshot JSON: {error.Message}"
