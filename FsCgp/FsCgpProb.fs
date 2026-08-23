namespace FsCgp

open System

/// A deterministic, per-run pseudo-random number generator.
/// Instances are deliberately not shared between workers: the evolution runner
/// derives one instance per offspring so results do not depend on scheduling.
type RandomSource(seed: int) =
    let mutable state = uint64 (int64 seed) + 0x9E3779B97F4A7C15UL

    member private _.NextUInt64Core() =
        state <- state + 0x9E3779B97F4A7C15UL
        let mutable z = state
        z <- (z ^^^ (z >>> 30)) * 0xBF58476D1CE4E5B9UL
        z <- (z ^^^ (z >>> 27)) * 0x94D049BB133111EBUL
        z ^^^ (z >>> 31)

    member this.NextUInt64() = this.NextUInt64Core()

    member this.NextDouble() =
        float (this.NextUInt64Core() >>> 11) * (1.0 / 9007199254740992.0)

    member this.NextInt(maxExclusive: int) =
        if maxExclusive <= 0 then
            invalidArg (nameof maxExclusive) "maxExclusive must be positive."

        let bound = uint64 maxExclusive
        let limit = UInt64.MaxValue - (UInt64.MaxValue % bound)
        let mutable value = this.NextUInt64Core()

        while value >= limit do
            value <- this.NextUInt64Core()

        int (value % bound)

    member this.NextInt(minInclusive: int, maxExclusive: int) =
        if minInclusive >= maxExclusive then
            invalidArg (nameof maxExclusive) "maxExclusive must be greater than minInclusive."

        minInclusive + this.NextInt(maxExclusive - minInclusive)

    member _.State = state

    member _.Restore(stateToRestore: uint64) = state <- stateToRestore

module Sampling =
    let requireProbability name value =
        if Double.IsNaN value || value < 0.0 || value > 1.0 then
            invalidArg name "The value must be between 0.0 and 1.0, inclusive."

    /// Samples exactly floor(fraction * length) elements without replacement,
    /// keeping at least one case when the source is non-empty and fraction > 0.
    let sampleFraction (rng: RandomSource) fraction (items: 'a[]) =
        requireProbability (nameof fraction) fraction

        if items.Length = 0 then
            [||]
        elif fraction = 0.0 then
            [||]
        elif fraction = 1.0 then
            Array.copy items
        else
            let count = max 1 (int (floor (fraction * float items.Length)))
            let copy = Array.copy items

            for i in 0 .. count - 1 do
                let j = rng.NextInt(i, copy.Length)
                let temp = copy.[i]
                copy.[i] <- copy.[j]
                copy.[j] <- temp

            copy.[0 .. count - 1]

    let shuffleInPlace (rng: RandomSource) (items: 'a[]) =
        for i in 0 .. items.Length - 2 do
            let j = rng.NextInt(i, items.Length)
            let temp = items.[i]
            items.[i] <- items.[j]
            items.[j] <- temp
