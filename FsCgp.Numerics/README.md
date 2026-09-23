# FsCgp.Numerics — constant-only refinement

An opt-in .NET 10 companion to FsCgp. Structure is evolved by FsCgp; this project
occasionally refines **existing active constants** with the caller's true loss.
It does not insert coefficients, alter genes, replace selection, or require MES
data. Genomes without eligible constants return `NoEligibleParameters` with zero
trial requests/evaluator calls. Core APIs and checkpoints are unchanged.

## Pull, build and test

Install .NET 10 SDK (validated with 10.0.401), Git, and access to nuget.org.

```text
git clone https://github.com/fwaris/FsCgp.git
cd FsCgp
git switch master
git pull --ff-only
dotnet restore FsCgp.Numerics.Tests --locked-mode
dotnet run --project FsCgp.Numerics.Tests -c Release --no-restore
dotnet restore FsCgp.Numerics.Example --locked-mode
dotnet run --project FsCgp.Numerics.Example -c Release --no-restore
dotnet test FsCgp.Tests -c Release
```

Tests are a fail-fast console harness: run them with `dotnet run`, not only
`dotnet test`. FsCgp.Numerics references `../FsCgp/FsCgp.fsproj` and Math.NET
Numerics **5.0.0** from NuGet.org. There is no private FsCgp package dependency.
If a later SDK changes implicit core dependencies, inspect the restore mismatch
and intentionally regenerate locks; never silently bypass them in a release.

## Integrate into your own experiment

Add a project reference to the checked-out companion:

```text
dotnet add YOUR_PROJECT.fsproj reference PATH_TO_CLONE/FsCgp.Numerics/FsCgp.Numerics.fsproj
```

Do not also reference an incompatible packaged FsCgp version. Use the same cloned
core across your evaluator and companion. This source integration requires no
published Numerics package. The project version remains an unpublished prototype.

```fsharp
open FsCgp.Numerics

// child has already been evaluated in this exact context; lower loss is better.
let options =
    NumericRefinement.defaultOptions CoordinateThenNelderMead childLoss

let result =
    NumericRefinement.refine compiled options
        (NumericRefinement.scalarLoss evaluateTrueLoss) child

// Feed BOTH values into normal survivor selection; do not retain stale fitness.
let candidateGenome, candidateLoss = result.Genome, result.Loss
```

For a maximizing fitness, use `childLoss = -childFitness` and
`evaluateTrueLoss genome = -evaluateTrueFitness genome`; returned fitness is
`-result.Loss`. Never pass a surrogate prediction as InitialLoss. A changed data
sample, objective or dropout panel requires a freshly evaluated initial loss.

`FsCgp.Numerics.Example` is a complete bounded (1+4) elitist evolution loop using
FsCgp random initialization and SingleActive mutation. It evaluates every child,
and every eighth generation refines at most one eligible child chosen BEFORE
comparing losses. The default is 48 additional trial requests. It runs enabled
and disabled variants from the same seed and reports loss and actual calls.
This is a caller-owned scheduling example, not a new automatic CgpRun hook.
For parallel runners use isolated per-child state and account for calls before
dispatching more work. Preserve the incumbent through ordinary elitist selection.

## Contract and alternatives

- `AllActive` traverses every output with actual primitive arities. Shared
  constant slots are one coordinate. `ExclusiveToOutputs [0]` excludes constants
  used by any unselected output. The scope mask stays fixed during refinement.
- Genes, inactive constants, unused operands and untouched exact constant bits
  remain unchanged. No algebraic simplification or additional constants.
- Default bounds are `c ± 2 * max(1, abs(c))`. Directed search tries offsets
  `+0.25s, -0.25s, +s, -s`, then bounded-request Math.NET Nelder–Mead.
- `RandomSearch seed` samples the same box with a separate deterministic stream.
  It is useful as an equal-request control, not guaranteed improvement.
- `LevenbergMarquardt` accepts `weightedLeastSquares` with predictions, targets,
  nonnegative weights and optional analytic Jacobian. Rows are observations and
  columns match supplied constant-slot order. The authoritative loss is weighted
  mean squared residual, not a trading metric or arbitrary scalar loss.
- The baseline has already been evaluated. MaxTrialRequests counts additional
  requests, including duplicates, invalid/bounds-rejected points and Jacobians.
  EvaluatorCalls counts callbacks, NOT cache misses. Record actual calculations,
  cache hits and wall time separately. Numerical calls consume real budgets.
- Accept only finite improvement exceeding `1e-8 * max(1, abs(initialLoss))`.
  Ties/non-improvements return the original. Cancellation returns the original
  with typed evidence. Infrastructure failures propagate; don't convert them
  into plausible fitness values.

## Cache, recovery and evidence

The caller owns caching. Include exact relevant genes/constants and all evaluation
context (data, objective, primitive semantics, randomness/dropout, normalization,
dependency versions). Reuse fitness only when those identities match. The test
harness uses an exact-genome cache; no separate active-cache prototype is required.

Record ParameterSlots, TrialRequests, EvaluatorCalls, JacobianCalls, Trials, Status
and Termination. Attribute structural improvement before refinement separately
from numeric improvement after it. Keep refined constants in the saved genome.

Determinism requires identical runtime/dependencies, objective, starting genome,
options and seed. Solver internals are not serialized. Checkpoint after completed
refinement, or replay an interrupted session from its original child/options/seed
using a verified caller cache/trial ledger. Account for replay time; never invent
a partially restored optimizer state. Dataset/context changes invalidate replay.

## Preliminary experimental evidence

The originating MES `mes-l1-cgp-motif-numeric-v1` pilot compared six arms: motif
reuse off/on crossed with no/random/directed tuning, across four exploration
seeds. At the recorded 48-generation checkpoint, only seed 14221 met its declared
preliminary promise gate. Its MotifsDirected advantage over MotifsRandom was
2.5125 fitness at common actual-call budget and 2.0270 at common active time.
Other seeds were mixed or had little/no numerical exposure. All reported final
training fitness values were negative; no out-of-sample profitability follows.

This release preserves the prototype library source (original SHA-256
`E82B18911609C1E04A56F7FA4D5581BA94D309DAEDEF33C64D8BD4951EE4B1E6`).
Only test cache integration and portable project/dependency setup were adapted.
The phenotype/cache branch is not a prerequisite; source APIs already exist on
master. No campaign data, genomes, market artifacts or Azure changes are included.
