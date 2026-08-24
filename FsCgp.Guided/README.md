# FsCgp.Guided

`FsCgp.Guided` adds an opt-in, application-independent offspring source to FsCgp. It does not change `CgpRun.run` or allow a proposal model to run generated code. A provider sees named inputs, permitted primitive names, printed leader programs, fitness/complexity, and application-supplied aggregate metrics. It returns small semantic graphs that are validated and compiled into normal `Genome` values.

The normal portfolio remains the majority operator. With the standard schedule it runs conventionally for 32 generations, asks for proposals every 16 generations, and reserves 10% of a batch (8--32 offspring) for proposals. Every fourth proposal epoch can be reviewed by a second provider tier. Invalid, oversized, non-topological, duplicate, or unavailable proposals are replaced by conventional children.

## Minimal provider

The provider is intentionally just one function. This permits a test double, a local heuristic, a cached experiment database, or the Codex adapter.

```fsharp
open System.Threading
open FsCgp
open FsCgp.CgpRun
open FsCgp.Guided

let describe (individual: Individual<float>) =
    { Metrics = Map.ofList [ "validationUtility", -individual.Loss ]
      Tags = Map.empty
      BehaviorSignature = None }

let provider: GuidanceProvider =
    fun (request, _) ->
        // A real provider derives these from request.Leaders and request.Primitives.
        async.Return
            (Ok
                { Model = "example"
                  ResponseId = None
                  PromptFingerprint = None
                  Proposals = [] })

let configuration =
    GuidedConfiguration.create
        evolutionConfig
        [| { Key = "x"; Description = "normalized signal" } |]
        "Minimize the supplied loss."
        describe
        provider
    |> GuidedConfiguration.withConstants
        { Encode = string
          TryDecode = fun value ->
              match System.Double.TryParse value with
              | true, parsed -> Ok parsed
              | false, _ -> Error "Expected a floating-point literal." }

let result =
    GuidedRun.runAsync compiledSpec configuration evaluator cases CancellationToken.None None
    |> Async.RunSynchronously
```

`GuidedRunResult.Run` is the ordinary FsCgp result. `GuidedRunResult.GuidanceEvents` records requests, model identifiers, compile/rejection reasons, fallback use, and proposal fingerprints.

## Semantic proposal shape

Proposals refer to inputs and earlier nodes by name, never integer genome loci:

```fsharp
{ Id = "mean-reversion-adjustment"
  ParentIds = [ leaderFingerprint ]
  Rationale = "combine the two validated inputs"
  Nodes =
    [ { Id = "adjustment"
        Function = "subtract"
        Arguments = [ Input "price"; Input "mean" ] } ]
  Outputs = [ Node "adjustment" ] }
```

The compiler enforces input count, unique names, primitive existence and arity, topological order, levels-back capacity, constant capacity, output count, and the core genome validator. It places the semantic graph in a compact valid suffix of the donor genome and retains no executable text from a provider.

## Fair ablations

Every run evaluates exactly the configured initial `Mu` plus `Lambda` children per generation (and any documented dropout re-evaluations), independent of accepted proposals. To run a matched conventional control with the same runner and portfolio:

```fsharp
let control = configuration |> GuidedConfiguration.withGuidanceDisabled
```

Keep the spec, cases, seed, `Mu`, `Lambda`, generation count, evaluator, replacement rule, and dropout policy fixed. Compare aggregate outcomes across independent seeds; do not promote a provider based on a single run.

## Optional Codex adapter

`FsCgp.Guided.Codex` is separate from the core companion. It calls a caller-supplied Codex CLI executable in a read-only sandbox with a timeout and strict JSON proposal schema. It caches the structured payload by prompt version, model, and request fingerprint. Its standard configuration uses `gpt-5.6-luna` at `max` effort for the fast tier and `gpt-5.6-sol` at `high` effort for the periodic review tier; both values are normal configuration fields.

```fsharp
open FsCgp.Guided.Codex

let codexProvider =
    CodexGuidanceConfig.standard codexCliPath workingDirectory cacheDirectory
    |> CodexGuidance.create
```

Use a verified standalone or VS Code Codex CLI path in long-running research. The adapter sends summaries only, disables generated-code execution by design, and treats CLI, schema, timeout, or cache failures as a conventional-offspring fallback.
