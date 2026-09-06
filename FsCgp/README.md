# FsCgp

FsCgp is a reproducible Cartesian Genetic Programming library for F# on .NET 10.

Version 4 introduces deterministic random streams, validated compiled specifications, configurable mutation and crossover operators, dropout dataset policies, and JSON genome/checkpoint persistence.

## Install

```powershell
dotnet add package FsCgp --version 4.0.0
```

Define stable-key primitives, compile a `CgpSpec`, then use `CgpRun.run` to evolve genomes. See the [repository README](https://github.com/fwaris/FsCgp#readme) for the full API, samples, persistence format, and graph viewer.

## Random initialization and optimization

`CgpRun.run` initializes its population randomly when `InitialGenome = None`, then
optimizes those genomes through mutation, crossover and survivor selection for the
configured generation budget. FsCgp is the evolutionary optimizer. An outer harness
is optional when comparing feature profiles, objectives or search configurations.

## Active-graph fitness cache

Expensive deterministic evaluators can opt into a bounded, thread-safe cache:

```fsharp
let dataFingerprint = ActiveGraph.datasetFingerprint StableValueCodec.float64
let cache =
    EvaluationCache.createFloat
        100_000
        "my-primitive-code-and-fitness-context-sha256"
        dataFingerprint
        compiledSpec
        evaluator

let result =
    CgpRun.run compiledSpec config cache.Evaluator cases cancellationToken progress
let statistics = cache.Statistics
```

The cache fingerprints the graph reachable from **all ordered outputs**, including
active constant values and shared nodes. Inactive nodes, unused argument slots,
unused constants, computational node positions and constant slot numbers do not
affect its identity. Shared nodes remain distinct from duplicated nodes, preserving
active-complexity penalties. It performs no algebraic simplification or operand
reordering. `ActiveGraph.fingerprint StableValueCodec.float64 compiledSpec genome`
exposes the same identity for application artifacts. The float codec preserves
exact IEEE-754 bits, including signed zero. Generic values require an explicit
`StableValueCodec<'a>` with a versioned `Fingerprint` and stable `EncodeBytes`.

Only opt in when evaluator results depend on the active graph and the declared
context, and are deterministic and finite. Include executable primitive semantics,
fitness/execution policy, closed-over datasets, folds, feature/encoder versions and
dropout masks in the context fingerprint. Primitive names alone do not identify
their executable behavior. Keep specifications and data immutable while cached.
Evaluators that inspect inactive genes, depend on time/randomness, or perform
required side effects should remain uncached.

The dataset callback must identify the **actual sample supplied on that call**.
The provided helper hashes all ordered inputs and expected values every time and
therefore handles resampling and edits. Applications with already-fingerprinted
immutable data may return their protected precomputed sample hash. Do not reuse
one fixed sample hash for different dropout samples. This memoizes whole fitness
evaluations; dynamic position inputs are still evaluated normally inside each miss.

Concurrent duplicate requests share a single evaluation. Exceptions and non-finite
fitness are rejected and removed, allowing a later retry. Completed entries use a
capacity-bounded LRU cache; additional in-flight entries exist only while callers
are evaluating. Returned evaluator closures are never shared between genomes.
`Statistics` reports hits, misses, actual calls, failures, evictions, completed
count and in-flight count. Existing run evaluation counts still count submitted
individuals; mutation, random streams, genomes, replacement and budgets are unchanged.

For checkpoint recovery, preserve `cache.Snapshot()` alongside the population
checkpoint using `EvaluationCache.saveSnapshot writer snapshot`. Read it with
`EvaluationCache.loadSnapshot reader`, then call `newCache.Restore(snapshot)` before
evaluating anything. Restore validates schema, context, content SHA-256, unique
keys, finite fitness and capacity and is all-or-nothing. Snapshots preserve completed
entries and their recency, not pending work or statistics. Store checkpoint/cache
files atomically at the application boundary. A cold cache remains correct after
restart; losing entries changes computation cost, not fitness or evolutionary RNG.
Snapshots are integrity-checked artifacts, not authenticated data from untrusted sources.

The bounded synthetic benchmark in `temp/ActiveCacheBenchmark.fsx` reports actual
calls and elapsed time for repeated active graphs and for evolutionary search.
Measure the cache in the real workload: hashing can outweigh savings for cheap
evaluators, and `SingleActive` deliberately changes an active allele on every child.

## Local prerelease

The cache API is packaged as `4.1.0-local.activecache.1` for local consumers.
From the repository root, run `dotnet fsi scripts/PublishLocal.fsx -- --preflight`
to inspect its destination, then `dotnet fsi scripts/PublishLocal.fsx -- --publish`
to test, pack and publish the core package to `E:\s\nuget_local`. The script records
test results and package/source fingerprints and refuses to overwrite an existing
version. It does not publish to nuget.org; public release is a separate operation.

## License

MIT
