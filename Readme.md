# FsCgp

FsCgp is a reproducible Cartesian Genetic Programming library for F# on .NET 10. Version 4 is a deliberate, breaking API redesign focused on correct CGP semantics, deterministic experiments, and research-friendly operators.

## Build and run

For opt-in constant-only optimization between evolutionary steps, see
[FsCgp.Numerics: integration guide](FsCgp.Numerics/README.md). It builds from
source with the core project and public Math.NET packages; no private feed is needed.

```powershell
dotnet build FsCgp.slnx --configuration Release
dotnet test FsCgp.Tests/FsCgp.Tests.fsproj --configuration Release
dotnet run --project FsCgpSamples/FsCgpSamples.fsproj --configuration Release
```

The console sample performs symbolic regression for `x^3 - 2x + 10` and prints the evolved expression.

## Graph viewer

`FsCgpTools` is a cross-platform Avalonia/FuncUI desktop viewer. It replaces the former Windows Forms/MSAGL application and shows a seeded CGP graph with a **Regenerate graph** action. The toolbar provides 25–300% zoom, and the canvas has persistent horizontal and vertical scrollbars for navigating large graphs.

```powershell
dotnet run --project FsCgpTools/FsCgpTools.fsproj --configuration Release
```

The default strategy is vertical (top-to-bottom). Use the **Vertical** and **Horizontal** toolbar buttons to select the MSAGL Sugiyama orientation without changing the graph or zoom level.

Use **Load saved genome...** to select a single-genome JSON document written with `CgpSer.saveGenome` or `saveGenomeTo`. A genome does not contain executable primitive definitions, so the graph viewer validates the file against `CgpGraph.createViewerSpecification()` (one input/output, 12 nodes, `+`, `-`, `*`, and two floating constants). A mismatched file is left unloaded and its validation error is shown in the toolbar.

The viewer uses the MSAGL 1.2.1 core package and its deterministic Sugiyama layered layout to position nodes and route edge splines; Avalonia remains responsible for rendering, zooming, and scrolling.
Routed edges are drawn as curved, directed lines with target arrowheads calculated by MSAGL.

`CgpGraph.makeGraph` converts an active `callGraph` result into a UI-independent `GraphDocument`; `CgpGraph.layout` runs MSAGL and produces node bounds plus sampled routed-edge geometry for any Avalonia or other frontend.

## Core API

Define primitives with stable `Key` values, then create and compile a `CgpSpec`. The key and arity are part of the checkpoint compatibility fingerprint, so retain them when resuming a search.

```fsharp
open System.Threading
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun

let primitives: Func<float>[] =
    [|
        { Key = "add"; F = (fun xs -> xs.[0] + xs.[1]); Arity = 2; Desc = "+" }
        { Key = "subtract"; F = (fun xs -> xs.[0] - xs.[1]); Arity = 2; Desc = "-" }
        { Key = "multiply"; F = (fun xs -> xs.[0] * xs.[1]); Arity = 2; Desc = "*" }
    |]

let specification =
    {
        NumInputs = 1
        NumOutputs = 1
        NumNodes = 30
        BackLevel = None       // all earlier computational nodes are available
        FunctionTable = primitives
        Constants = Some(floatConsts 3 100.0)
    }

let compiled = compile specification
```

`BackLevel = Some 1` allows every input and only the immediately preceding computational node. `None` allows every earlier computational node. Specifications and genomes are validated before evaluation or evolution.

Create record-based test cases and an evaluator. The loss function receives `expected` first and `prediction` second; `createEvaluator` returns the mean finite loss over the supplied cases.

```fsharp
let cases =
    [| -1.0; 0.0; 1.0 |]
    |> Array.map (fun x -> { Inputs = [| x |]; Expected = [| x * x + 1.0 |] })

let squaredError (expected: float[]) (prediction: float[]) =
    let error = expected.[0] - prediction.[0]
    error * error

let fitness = createEvaluator compiled squaredError
```

## Evolution configuration

`Mu` is the number of parents and `Lambda` is the total number of offspring per generation. It is not the number of offspring per parent. Random immigrants are configured explicitly; there is no hidden exploratory population.

```fsharp
let configuration: RunConfig<float> =
    {
        defaultRunConfig<float> 42 with
            Mu = 20
            Lambda = 40
            Replacement = MuPlusLambda
            Mutation = SingleActive
            Crossover = NodeOnePoint 0.5
            Selection = ParetoLossAndComplexity
            MaxGenerations = 10_000
            TerminateWhen = Some(fun stats -> stats.BestLoss < 0.000001)
    }

let result =
    run compiled configuration fitness cases CancellationToken.None None

printfn "%s" (printGenome compiled result.Best.Genome)
```

The seed controls every random choice. Runs give the same result with sequential or parallel evaluation, provided the primitive functions and loss function are themselves deterministic. `MaxDegreeOfParallelism` controls parallel evaluation across genomes; test cases are evaluated sequentially inside each genome evaluation to avoid nested parallelism.

## Optional LLM-guided evolution

`FsCgp.Guided` is an opt-in companion for mixing LLM-proposed semantic graphs
with ordinary CGP offspring. It leaves `CgpRun.run` unchanged: conventional
selection, mutation, crossover, fitness evaluation, and the core genome format
remain the source of truth.

A guidance provider receives only named inputs, permitted primitive names,
printed leader programs, fitness/complexity summaries, and application-supplied
aggregate diagnostics. It returns a small semantic graph, never executable
code. The companion validates primitive names and arities, input names,
topological order, levels-back capacity, constant capacity, output count, and
the resulting core `Genome` before the normal evaluator scores it. Invalid,
timed-out, unavailable, or rejected proposals simply fall back to conventional
offspring generation.

```fsharp
open System.Threading
open FsCgp.Guided
open FsCgp.Guided.Codex

let provider =
    CodexGuidanceConfig.standard codexCliPath workingDirectory cacheDirectory
    |> CodexGuidance.create

let guidedConfiguration =
    GuidedConfiguration.create
        configuration
        namedInputs
        "Improve the supplied objective using only these causal inputs and primitives."
        describeCandidate
        provider

let guidedResult =
    GuidedRun.runAsync
        compiled
        guidedConfiguration
        fitness
        cases
        CancellationToken.None
        None
    |> Async.RunSynchronously
```

The optional `FsCgp.Guided.Codex` adapter runs a caller-supplied, verified Codex
CLI in a read-only sandbox with a strict JSON schema, timeout, and
request-fingerprint cache. `GuidedRunResult` retains the ordinary FsCgp result
and adds an audit trail of requests, model identifiers, compiler outcomes,
fallbacks, and proposal evaluations, including whether a proposal survived
selection or beat its incumbent. Guidance is therefore measurable rather than a
hidden change to the evolutionary process.

See [FsCgp.Guided/README.md](FsCgp.Guided/README.md) for the provider contract,
scheduling controls, a deterministic disabled-guidance control, and the Codex
adapter configuration.

## Mutation and crossover

Select mutation and crossover explicitly in `RunConfig`.

| Choice | Behaviour |
| --- | --- |
| `Point rate` | Independently mutates each structural gene and ephemeral constant value with probability `rate`. Mutated integer genes always choose a different valid allele. |
| `SingleActive` | Accumulates mutations until at least one active structural gene or active constant changes. |
| `WholeNode rate` | Regenerates the function and operand genes of each selected node as a structural unit. |
| `MutationOnly` | Clones the selected parent before mutation. |
| `NodeOnePoint probability` | Copies a suffix only at node boundaries, never splitting an instruction. |
| `Subgraph probability` | Copies an active donor subgraph and connects it to an output. |

`NodeOnePoint` and `Subgraph` are intended for population strategies where preserving valid node instructions and expressed structure is important. All produced children are revalidated against the compiled topology.

## Dataset policies and selection

`FullDataset` is the default. `Dropout(fraction, resampleEvery)` samples without replacement and uses the same sample for parents and children within a generation. Whenever the sample changes, every parent is reevaluated before selection.

Use `LossOnly` for ordinary scalar fitness, or `ParetoLossAndComplexity` to retain non-dominated loss/active-gene trade-offs. `GenerationStats` reports the generation, total evaluations, sampled dataset size, best loss, active-gene complexity, and median loss through the optional `IProgress<GenerationStats>` argument.

## Genome inspection and persistence

`Genome` is opaque outside the library. Use `randomGenome compiled (RandomSource seed)`, `copyGenome`, `genomeGenes`, and `genomeConstants` rather than constructing or mutating a genome directly.

Checkpoints are JSON documents. They carry the generation, random-stream state, population, and a stable specification fingerprint.

```fsharp
open System.IO
open FsCgp.CgpSer

let checkpoint = checkpointFromResult compiled result

do
    use writer = File.CreateText "search-checkpoint.json"
    saveCheckpoint writer compiled checkpoint

let loadSavedCheckpoint path =
    use reader = File.OpenText path
    loadCheckpoint<float> reader compiled

// Later, after recreating the same compiled specification:
match loadSavedCheckpoint "search-checkpoint.json" with
| Ok saved ->
    let resumed =
        run
            compiled
            { configuration with
                MaxGenerations = configuration.MaxGenerations + 10_000
                ResumeFrom = Some saved }
            fitness
            cases
            CancellationToken.None
            None
    printfn "%A" resumed.Status
| Error message -> failwith message
```

`saveGenome` and `loadGenome` provide the same validated JSON format for a single genome. Resuming uses the saved random state and is supported for `FullDataset` runs; a dropout run cannot be resumed because its transient sample is intentionally not checkpointed.

## Migrating from v3

- `MutationRate` was removed from `CgpSpec`; use `RunConfig.Mutation`.
- `runMuPlusLambda` and the dynamic runner were replaced by `CgpRun.run` with a `RunConfig`.
- Test cases are `{ Inputs; Expected }` records, not tuples.
- `randomGenome` and all mutation/crossover operations require a `RandomSource`.
- Genomes can no longer be created with a `G` field or mutated in place.
- `Func` now requires a stable `Key` in addition to `F`, `Arity`, and `Desc`.

## Samples

All samples run under F# Interactive:

```powershell
dotnet fsi --exec FsCgpSamples/scripts/BaseTest.fsx
dotnet fsi --exec FsCgpSamples/scripts/Polynomial.fsx
dotnet fsi --exec FsCgpSamples/scripts/PolynomialDynamic.fsx
dotnet fsi --exec FsCgpSamples/scripts/TestPrint.fsx
dotnet fsi --exec FsCgpSamples/scripts/TestSerialization.fsx
dotnet fsi --exec FsCgpSamples/scripts/CgpArt.fsx
```

[Polynomial.fsx](FsCgpSamples/scripts/Polynomial.fsx) is the symbolic-regression example. [CgpArt.fsx](FsCgpSamples/scripts/CgpArt.fsx) writes a portable PPM image to the system temporary directory. The image assets below are retained from the original examples.

## Further reading

See [Chapter 2: Cartesian Genetic Programming, Julian F. Miller](https://www.springer.com/cda/content/document/cda_downloaddocument/9783642173097-c2.pdf) for a comprehensive tutorial.

## Historical images

<a href="art/FunctionGraph.bmp"><img src="art/FunctionGraph.bmp" height="150"></a>

<a href="art/Picture1.png"><img src="art/Picture1.png" height="150"></a>
<a href="art/Picture2.png"><img src="art/Picture2.png" height="150"></a>
<a href="art/Picture3.png"><img src="art/Picture3.png" height="150"></a>
<a href="art/Picture4.png"><img src="art/Picture4.png" height="150"></a>
