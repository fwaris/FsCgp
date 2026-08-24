namespace FsCgp.Guided.Codex

open System
open System.Diagnostics
open System.IO
open System.Security.Cryptography
open System.Text
open System.Text.Json
open System.Threading
open System.Threading.Tasks
open FsCgp.Guided

type CodexModel =
    { Name: string
      ReasoningEffort: string }

/// Settings for the optional, process-isolated Codex CLI adapter.
type CodexGuidanceConfig =
    { Executable: string
      WorkingDirectory: string
      CacheDirectory: string
      Timeout: TimeSpan
      PromptVersion: string
      FastModel: CodexModel
      DeepModel: CodexModel }

type CachedGuidance =
    { Model: string
      PromptFingerprint: string
      ResponseId: string option
      Payload: string }

module CodexGuidanceConfig =
    let standard executable workingDirectory cacheDirectory =
        { Executable = executable
          WorkingDirectory = workingDirectory
          CacheDirectory = cacheDirectory
          Timeout = TimeSpan.FromMinutes 15.0
          PromptVersion = "semantic-cgp-v1"
          FastModel =
            { Name = "gpt-5.6-luna"
              ReasoningEffort = "max" }
          DeepModel =
            { Name = "gpt-5.6-sol"
              ReasoningEffort = "high" } }

module CodexGuidance =
    let private jsonOptions =
        JsonSerializerOptions(WriteIndented = true, PropertyNamingPolicy = JsonNamingPolicy.CamelCase)

    let private sha256 (value: string) =
        value |> Encoding.UTF8.GetBytes |> SHA256.HashData |> Convert.ToHexString

    let private tryProperty (name: string) (element: JsonElement) =
        match element.TryGetProperty name with
        | true, value -> Some value
        | false, _ -> None

    let private requiredString (name: string) (element: JsonElement) : Result<string, string> =
        match tryProperty name element with
        | Some value when
            value.ValueKind = JsonValueKind.String
            && not (String.IsNullOrWhiteSpace(value.GetString()))
            ->
            Ok(value.GetString())
        | _ -> Error $"Missing or invalid '{name}'."

    let private optionalString (name: string) (element: JsonElement) : string option =
        match tryProperty name element with
        | Some value when value.ValueKind = JsonValueKind.String -> Some(value.GetString())
        | _ -> None

    let private readStringArray (name: string) (element: JsonElement) : Result<string list, string> =
        match tryProperty name element with
        | Some value when value.ValueKind = JsonValueKind.Array ->
            value.EnumerateArray()
            |> Seq.map (fun item ->
                if item.ValueKind = JsonValueKind.String then
                    Ok(item.GetString())
                else
                    Error $"'{name}' must contain strings.")
            |> Seq.toList
            |> List.fold
                (fun state next ->
                    match state, next with
                    | Ok values, Ok value -> Ok(value :: values)
                    | Error error, _ -> Error error
                    | _, Error error -> Error error)
                (Ok [])
            |> Result.map List.rev
        | None -> Ok []
        | _ -> Error $"'{name}' must be an array."

    let private parseArgument (element: JsonElement) : Result<SemanticArgument, string> =
        match requiredString "kind" element, requiredString "value" element with
        | Ok "input", Ok value -> Ok(Input value)
        | Ok "node", Ok value -> Ok(Node value)
        | Ok "literal", Ok value -> Ok(Literal value)
        | Ok kind, Ok _ -> Error $"Unsupported argument kind '{kind}'."
        | Error error, _ -> Error error
        | _, Error error -> Error error

    let private parseArguments (name: string) (element: JsonElement) : Result<SemanticArgument list, string> =
        match tryProperty name element with
        | Some value when value.ValueKind = JsonValueKind.Array ->
            value.EnumerateArray()
            |> Seq.map parseArgument
            |> Seq.toList
            |> List.fold
                (fun state next ->
                    match state, next with
                    | Ok values, Ok value -> Ok(value :: values)
                    | Error error, _ -> Error error
                    | _, Error error -> Error error)
                (Ok [])
            |> Result.map List.rev
        | _ -> Error $"Missing or invalid '{name}'."

    let private parseNode (element: JsonElement) : Result<SemanticNode, string> =
        match requiredString "id" element, requiredString "function" element, parseArguments "arguments" element with
        | Ok id, Ok functionName, Ok arguments ->
            Ok
                { Id = id
                  Function = functionName
                  Arguments = arguments }
        | Error error, _, _ -> Error error
        | _, Error error, _ -> Error error
        | _, _, Error error -> Error error

    let private parseNodes (element: JsonElement) : Result<SemanticNode list, string> =
        match tryProperty "nodes" element with
        | Some value when value.ValueKind = JsonValueKind.Array ->
            value.EnumerateArray()
            |> Seq.map parseNode
            |> Seq.toList
            |> List.fold
                (fun state next ->
                    match state, next with
                    | Ok values, Ok value -> Ok(value :: values)
                    | Error error, _ -> Error error
                    | _, Error error -> Error error)
                (Ok [])
            |> Result.map List.rev
        | _ -> Error "Missing or invalid 'nodes'."

    let private parseProgram (element: JsonElement) : Result<SemanticProgram, string> =
        match
            requiredString "id" element,
            readStringArray "parentIds" element,
            optionalString "rationale" element,
            parseNodes element,
            parseArguments "outputs" element
        with
        | Ok id, Ok parentIds, rationale, Ok nodes, Ok outputs ->
            Ok
                { Id = id
                  ParentIds = parentIds
                  Rationale = rationale |> Option.defaultValue ""
                  Nodes = nodes
                  Outputs = outputs }
        | Error error, _, _, _, _ -> Error error
        | _, Error error, _, _, _ -> Error error
        | _, _, _, Error error, _ -> Error error
        | _, _, _, _, Error error -> Error error

    /// Parses the structured semantic response independent of the Codex process.
    /// Applications can use this to test a cached or mocked response.
    let tryParsePayload
        (model: string)
        (promptFingerprint: string)
        (payload: string)
        : Result<GuidanceResponse, string> =
        try
            use document = JsonDocument.Parse payload
            let root = document.RootElement

            match tryProperty "proposals" root with
            | Some proposals when proposals.ValueKind = JsonValueKind.Array ->
                let parsed = proposals.EnumerateArray() |> Seq.map parseProgram |> Seq.toList

                let programs =
                    parsed
                    |> List.fold
                        (fun state next ->
                            match state, next with
                            | Ok values, Ok value -> Ok(value :: values)
                            | Error error, _ -> Error error
                            | _, Error error -> Error error)
                        (Ok [])
                    |> Result.map List.rev

                programs
                |> Result.map (fun values ->
                    { Model = model
                      ResponseId = optionalString "responseId" root
                      PromptFingerprint = Some promptFingerprint
                      Proposals = values })
            | _ -> Error "Structured response does not contain a proposals array."
        with :? JsonException as error ->
            Error $"Invalid structured response: {error.Message}"

    let private proposalSchema =
        """{
  "type": "object",
  "additionalProperties": false,
  "required": ["responseId", "proposals"],
  "properties": {
    "responseId": { "type": ["string", "null"] },
    "proposals": {
      "type": "array",
      "items": {
        "type": "object",
        "additionalProperties": false,
        "required": ["id", "parentIds", "rationale", "nodes", "outputs"],
        "properties": {
          "id": { "type": "string" },
          "parentIds": { "type": "array", "items": { "type": "string" } },
          "rationale": { "type": "string" },
          "nodes": {
            "type": "array",
            "items": {
              "type": "object",
              "additionalProperties": false,
              "required": ["id", "function", "arguments"],
              "properties": {
                "id": { "type": "string" },
                "function": { "type": "string" },
                "arguments": { "$ref": "#/$defs/arguments" }
              }
            }
          },
          "outputs": { "$ref": "#/$defs/arguments" }
        }
      }
    }
  },
  "$defs": {
    "arguments": {
      "type": "array",
      "items": {
        "type": "object",
        "additionalProperties": false,
        "required": ["kind", "value"],
        "properties": {
          "kind": { "type": "string", "enum": ["input", "node", "literal"] },
          "value": { "type": "string" }
        }
      }
    }
  }
}"""

    let private renderRequest (request: GuidanceRequest) =
        let inputs =
            request.Inputs
            |> List.map (fun input -> $"- {input.Key}: {input.Description}")
            |> String.concat Environment.NewLine

        let primitives =
            request.Primitives
            |> List.map (fun primitive -> $"- {primitive.Key}/{primitive.Arity}: {primitive.Description}")
            |> String.concat Environment.NewLine

        let leaders =
            request.Leaders
            |> List.map (fun leader ->
                let metrics =
                    leader.Metrics
                    |> Map.toList
                    |> List.map (fun (key, value) -> $"{key}={value:G6}")
                    |> String.concat ", "

                $"""leader {leader.Fingerprint}
loss={leader.Loss:G8}; complexity={leader.Complexity}; activeNodes={leader.ActiveNodeCount}; metrics={metrics}
program:
{leader.Program}""")
            |> String.concat Environment.NewLine

        let drafts =
            request.Drafts
            |> List.map (fun draft -> $"draft {draft.Id}:{Environment.NewLine}{SemanticProgram.render draft}")
            |> String.concat Environment.NewLine

        let mode =
            match request.Tier with
            | Fast -> "Propose diverse, small semantic changes to the leaders."
            | DeepReview -> "Review the fast drafts and return only the strongest revised semantic proposals."

        $"""You are a constrained Cartesian Genetic Programming proposal operator.
{mode}
You must not use tools, read files, run code, access a network, or return source code or raw integer genes.
Return only the JSON object required by the supplied schema.

Problem:
{request.ProblemDescription}

Named inputs:
{inputs}

Available primitives (use their keys exactly and with exact arity):
{primitives}

Leaders (fingerprints may be used as parentIds):
{leaders}

Recent operator outcomes:
{String.concat Environment.NewLine request.RecentEvents}

Fast drafts, if any:
{drafts}

Return at most {request.RequestedCount} proposals. Nodes must be in dependency order. Arguments are tagged input/node/literal objects. Literals are optional and must be parseable by the application. Favor causal, compact changes that differ meaningfully from their parent."""

    let private extractPayload (output: string) =
        let tryPayload value =
            match tryParsePayload "unknown" "unknown" value with
            | Ok _ -> Some value
            | Error _ -> None

        match tryPayload output with
        | Some payload -> Some payload
        | None ->
            output.Split([| '\r'; '\n' |], StringSplitOptions.RemoveEmptyEntries)
            |> Array.tryPick (fun line ->
                try
                    use document = JsonDocument.Parse line

                    let rec strings (element: JsonElement) : seq<string> =
                        seq {
                            match element.ValueKind with
                            | JsonValueKind.String ->
                                match element.GetString() with
                                | null -> ()
                                | value -> yield value
                            | JsonValueKind.Array ->
                                for item in element.EnumerateArray() do
                                    yield! strings item
                            | JsonValueKind.Object ->
                                for property in element.EnumerateObject() do
                                    yield! strings property.Value
                            | _ -> ()
                        }

                    document.RootElement |> strings |> Seq.tryPick tryPayload
                with :? JsonException ->
                    None)

    let private runProcess
        (config: CodexGuidanceConfig)
        (model: CodexModel)
        (schemaPath: string)
        (prompt: string)
        (cancellationToken: CancellationToken)
        : Async<Result<string, string>> =
        async {
            try
                let startInfo = ProcessStartInfo()
                startInfo.FileName <- config.Executable
                startInfo.WorkingDirectory <- config.WorkingDirectory
                startInfo.UseShellExecute <- false
                startInfo.CreateNoWindow <- true
                startInfo.RedirectStandardInput <- true
                startInfo.RedirectStandardOutput <- true
                startInfo.RedirectStandardError <- true

                [ "exec"
                  "--json"
                  "--color"
                  "never"
                  "--ephemeral"
                  "--sandbox"
                  "read-only"
                  "--model"
                  model.Name
                  "-c"
                  $"model_reasoning_effort={model.ReasoningEffort}"
                  "--output-schema"
                  schemaPath
                  "-" ]
                |> List.iter startInfo.ArgumentList.Add

                use cliProcess = new Process(StartInfo = startInfo)

                if not (cliProcess.Start()) then
                    return Error "Codex CLI did not start."
                else
                    let stdoutTask = cliProcess.StandardOutput.ReadToEndAsync(cancellationToken)
                    let stderrTask = cliProcess.StandardError.ReadToEndAsync(cancellationToken)
                    do! cliProcess.StandardInput.WriteAsync(prompt) |> Async.AwaitTask
                    cliProcess.StandardInput.Close()
                    let waitTask = cliProcess.WaitForExitAsync(cancellationToken)
                    let timeoutTask = Task.Delay(config.Timeout, cancellationToken)
                    let! completed = Task.WhenAny(waitTask, timeoutTask) |> Async.AwaitTask

                    if obj.ReferenceEquals(completed, timeoutTask) then
                        cliProcess.Kill(true)
                        return Error $"Codex guidance timed out after {config.Timeout}."
                    else
                        do! waitTask |> Async.AwaitTask
                        let! stdout = stdoutTask |> Async.AwaitTask
                        let! stderr = stderrTask |> Async.AwaitTask

                        if cliProcess.ExitCode <> 0 then
                            return
                                Error(
                                    $"Codex CLI exited with {cliProcess.ExitCode}. stdout: {stdout} stderr: {stderr}"
                                )
                        else
                            return Ok stdout
            with
            | :? OperationCanceledException -> return Error "Codex guidance was cancelled."
            | error -> return Error $"Could not invoke Codex CLI: {error.Message}"
        }

    let private canonicalRequest (request: GuidanceRequest) = renderRequest request

    /// Creates a cached, structured Codex CLI provider. The provider receives only
    /// leader summaries and never grants generated text permission to execute code.
    let create (config: CodexGuidanceConfig) : GuidanceProvider =
        fun (request, cancellationToken) ->
            async {
                if String.IsNullOrWhiteSpace config.Executable then
                    return Error "Codex executable is required."
                elif not (File.Exists config.Executable) then
                    return Error $"Codex executable does not exist: {config.Executable}"
                else
                    Directory.CreateDirectory config.CacheDirectory |> ignore

                    let model =
                        if request.Tier = Fast then
                            config.FastModel
                        else
                            config.DeepModel

                    let prompt = renderRequest request

                    let promptFingerprint =
                        sha256 $"{config.PromptVersion}|{model.Name}|{canonicalRequest request}|{prompt}"

                    let cachePath = Path.Combine(config.CacheDirectory, $"{promptFingerprint}.json")

                    let! payload =
                        async {
                            if File.Exists cachePath then
                                try
                                    let! cachedText =
                                        File.ReadAllTextAsync(cachePath, cancellationToken) |> Async.AwaitTask

                                    let cached = JsonSerializer.Deserialize<CachedGuidance>(cachedText, jsonOptions)

                                    if isNull (box cached) || cached.Model <> model.Name then
                                        return Error "Cached guidance entry is invalid."
                                    else
                                        return Ok(cached.Payload, cached.ResponseId)
                                with error ->
                                    return Error $"Could not read guidance cache: {error.Message}"
                            else
                                let schemaPath =
                                    Path.Combine(config.CacheDirectory, "semantic-cgp-proposal.schema.json")

                                File.WriteAllText(schemaPath, proposalSchema)
                                let! response = runProcess config model schemaPath prompt cancellationToken

                                match response with
                                | Error error -> return Error error
                                | Ok rawOutput ->
                                    match extractPayload rawOutput with
                                    | None -> return Error "Codex CLI completed without a structured proposal payload."
                                    | Some structuredPayload ->
                                        let cache =
                                            { Model = model.Name
                                              PromptFingerprint = promptFingerprint
                                              ResponseId = None
                                              Payload = structuredPayload }

                                        let text = JsonSerializer.Serialize(cache, jsonOptions)

                                        do!
                                            File.WriteAllTextAsync(cachePath, text, cancellationToken)
                                            |> Async.AwaitTask

                                        return Ok(structuredPayload, None)
                        }

                    match payload with
                    | Error error -> return Error error
                    | Ok(structuredPayload, responseId) ->
                        match tryParsePayload model.Name promptFingerprint structuredPayload with
                        | Error error -> return Error error
                        | Ok response ->
                            return
                                Ok
                                    { response with
                                        ResponseId = responseId |> Option.orElse response.ResponseId }
            }
