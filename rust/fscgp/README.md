# FsCgp for Rust

This crate ports the five modules in FsCgp v4.0.0. The reference revision used for qualification is `078c006372f69f4eaaf0b743529e2db9e7a6aacd`. The core has no .NET runtime dependency.

```rust
use fscgp::{Primitive, RandomSource, Spec};

let spec = Spec::new(2, 1, 12, Some(4),
    vec![Primitive::new("add", 2, |args: &[f64]| args[0] + args[1])], None)?;
let genome = spec.random(&mut RandomSource::new(42));
let mut evaluator = spec.evaluator(&genome)?;
let result = evaluator.evaluate(&[2.0, 4.0])?;
# Ok::<(), String>(())
```

| F# module | Rust interface and qualification |
|---|---|
| FsCgpProb | `RandomSource` exposes state, restoration, bounded draws, sampling and shuffle. Seeded offspring and final RNG states are checked against F#. |
| CgpBase | `Spec`, `Genome`, `graph`, and `variation` cover topology, constant policies, validation, generation, active masks, reference and compiled evaluation, graph formatting, mutation and crossover. `numeric::Scalar` also supports specialized nullary, unary and binary floating-point operations. The generic evaluator accepts any arity. |
| CgpRun | `Spec::run` and `run_async` handle seeded search, replacement, loss or Pareto selection, parallel scoring, dropout, immigrants, resume, cancellation, termination, and progress. The asynchronous provider receives ordered child seeds and owns the lambda batch. The observer receives the evaluated generation. Return true from the observer to terminate. |
| CgpSer | `checkpoint` reads and writes schema-1 JSON through readers and writers. Pass a file to save or load a checkpoint. Single genomes use the same one-member checkpoint representation. Keys, arities, topology and constant counts determine the specification fingerprint. Both runtimes must supply equivalent functions for those keys. |
| FsCgpObservableExt | `observable::channel` supplies the publisher and ordered subscriptions. It supports completion, subscription disposal, queue-depth yielding, latest-value pairing, separation, indexing, and running extrema. Native Rust consumers can hold the subscription guard and complete the publisher explicitly. |

Use an evaluator per concurrently scored genome. Use `evaluate_into` or `batch` to retain output capacity. `Spec::connection_sources` takes a zero-based computational node index. Stored genome references use the F# numbering with inputs first. Full-dataset checkpoints support deterministic resume. Dropout resume requires additional sample state and both implementations reject it.

## Verification

Run `cargo test --release --locked` from this directory. The F# oracle in `tests/reference` and Rust example in `examples/reference.rs` compare all survivors for three seeded search configurations at one and four workers. They also test checkpoint exchange across runtimes.

With IBDataDownloader checked out beside FsCgp, run the following from IBDataDownloader for the coupled fitting benchmark and core tests. The benchmark requires the local sealed representative-session and source campaign artifacts.

```powershell
./src/CgpTraining/Benchmarks/FsCgpRust/Compare.ps1
```

The runner checks the historical data pins before exporting the fitting-only workloads. Its measurements and report are in `IBDataDownloader/temp/rust-cgp/`.
