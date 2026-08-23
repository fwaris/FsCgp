# FsCgp

FsCgp is a reproducible Cartesian Genetic Programming library for F# on .NET 10.

Version 4 introduces deterministic random streams, validated compiled specifications, configurable mutation and crossover operators, dropout dataset policies, and JSON genome/checkpoint persistence.

## Install

```powershell
dotnet add package FsCgp --version 4.0.0
```

Define stable-key primitives, compile a `CgpSpec`, then use `CgpRun.run` to evolve genomes. See the [repository README](https://github.com/fwaris/FsCgp#readme) for the full API, samples, persistence format, and graph viewer.

## License

MIT
