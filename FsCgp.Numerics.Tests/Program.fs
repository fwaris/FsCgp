module FsCgp.Numerics.Tests

open System
open System.Collections.Generic
open System.Threading
open FsCgp
open FsCgp.Numerics

let mutable checks = 0

let check name condition =
    checks <- checks + 1

    if not condition then
        failwith $"FAILED: {name}"

let functionTable: FsCgp.Func<float>[] =
    [| { Key = "id"
         Arity = 1
         F = (fun x -> x[0])
         Desc = "identity" }
       { Key = "mul"
         Arity = 2
         F = (fun x -> x[0] * x[1])
         Desc = "multiply" }
       { Key = "add"
         Arity = 2
         F = (fun x -> x[0] + x[1])
         Desc = "add" } |]

let compiled =
    CgpBase.compile
        { NumInputs = 1
          NumOutputs = 2
          NumNodes = 9
          BackLevel = None
          FunctionTable = functionTable
          Constants = Some(CgpBase.floatConsts 4 1.0) }

let genes =
    [| 0
       0
       0
       2
       0
       1
       0
       1
       0
       3
       2
       3
       0
       2
       0
       1
       5
       3
       0
       0
       0
       3
       6
       7
       1
       0
       8
       4
       8 |]

let constants = [| 1.0; 0.0; 0.0; -0.0 |]

let create genes constants =
    CgpBase.tryCreateGenome compiled genes constants |> Result.defaultWith failwith

let shared = create genes constants
let polynomialGenes = Array.copy genes
polynomialGenes[compiled.OutputOffset + 1] <- 0
let polynomial = create polynomialGenes constants
let x = [| -2.0; -1.0; 0.0; 1.0; 2.0 |]

let predictions genome =
    x
    |> Array.map (fun value -> CgpBase.evalGenome compiled genome [| value |] |> Array.head)

let problem =
    { Targets = x |> Array.map (fun value -> 2.0 * value + 1.0)
      Weights = [| 1.; 2.; 3.; 2.; 1. |]
      Predict = predictions
      Jacobian = None }

let objective = NumericRefinement.weightedLeastSquares problem
let initialLoss = NumericRefinement.evaluateLoss objective polynomial

[<EntryPoint>]
let main _ =
    check "all active slots" (NumericRefinement.eligibleSlots compiled AllActive shared = [| 0; 1; 2 |])

    check
        "exclusive selected output excludes shared constant alias"
        (NumericRefinement.eligibleSlots compiled (ExclusiveToOutputs [ 0 ]) shared = [| 1 |])

    check
        "other output exclusive"
        (NumericRefinement.eligibleSlots compiled (ExclusiveToOutputs [ 1 ]) shared = [| 2 |])

    check "empty output scope" (NumericRefinement.eligibleSlots compiled (ExclusiveToOutputs []) shared = [||])
    let unaryGenes = Array.copy genes
    unaryGenes[compiled.OutputOffset] <- 6
    unaryGenes[compiled.OutputOffset + 1] <- 0

    check
        "unused operand is ignored"
        (NumericRefinement.eligibleSlots compiled AllActive (create unaryGenes constants) = [| 2 |])

    let checkResult name (result: RefinementResult) =
        check (name + " strict improvement") (result.Status = Improved && result.Loss < initialLoss)
        check (name + " immutable genes") (CgpBase.genomeGenes result.Genome = polynomialGenes)

        check
            (name + " inactive signed zero preserved")
            (BitConverter.DoubleToInt64Bits((CgpBase.genomeConstants result.Genome)[3]) = Int64.MinValue)

        check (name + " inactive slot preserved") ((CgpBase.genomeConstants result.Genome)[2] = 0.0)
        check (name + " trial accounting") (result.TrialRequests <= 48 && result.Trials.Length = result.TrialRequests)
        check (name + " authoritative replay") (NumericRefinement.evaluateLoss objective result.Genome = result.Loss)
        check (name + " original untouched") (CgpBase.genomeConstants polynomial = constants)

    let directed =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss)
            objective
            polynomial

    checkResult "directed" directed

    check
        "coordinate and simplex phases present"
        (directed.Trials |> Array.exists (fun trial -> trial.Phase = "coordinate")
         && directed.Trials |> Array.exists (fun trial -> trial.Phase = "nelder-mead"))

    check "directed solved polynomial" (directed.Loss < 0.01)

    let random =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions (RandomSearch 7819) initialLoss)
            objective
            polynomial

    checkResult "random" random

    let replay =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions (RandomSearch 7819) initialLoss)
            objective
            polynomial

    check
        "separate deterministic random stream"
        (replay.Loss = random.Loss
         && CgpBase.genomeConstants replay.Genome = CgpBase.genomeConstants random.Genome
         && replay.Trials = random.Trials)

    check
        "same box"
        (random.Trials
         |> Array.forall (fun trial -> trial.Values |> Array.forall (fun value -> value >= -2.0 && value <= 3.0)))

    let lm =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions LevenbergMarquardt initialLoss)
            objective
            polynomial

    checkResult "numerical LM" lm
    check "numerical LM known solution" (lm.Loss < 1e-8)

    let supplied =
        WeightedLeastSquares
            { problem with
                Jacobian =
                    Some(fun _ slots ->
                        x
                        |> Array.map (fun value ->
                            slots
                            |> Array.map (function
                                | 0 -> value
                                | 1 -> 1.0
                                | _ -> 0.0))) }

    let lmJac =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions LevenbergMarquardt initialLoss)
            supplied
            polynomial

    checkResult "analytic LM" lmJac
    check "analytic LM known solution" (lmJac.Loss < 1e-8 && lmJac.JacobianCalls > 0)

    let exclusiveObjective =
        ScalarLoss(fun genome -> pown ((CgpBase.genomeConstants genome)[1] - 1.0) 2)

    let exclusive =
        NumericRefinement.refine
            compiled
            { NumericRefinement.defaultOptions CoordinateThenNelderMead 1.0 with
                Scope = ExclusiveToOutputs [ 0 ] }
            exclusiveObjective
            shared

    check "selected-output improvement" (exclusive.Status = Improved)

    check
        "protected output identical"
        (x
         |> Array.forall (fun input ->
             (CgpBase.evalGenome compiled shared [| input |])[1] = (CgpBase.evalGenome
                 compiled
                 exclusive.Genome
                 [| input |])[1]))

    check "shared slot identity preserved" ((CgpBase.genomeConstants exclusive.Genome)[0] = constants[0])

    let none =
        NumericRefinement.refine
            compiled
            { NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss with
                Scope = ExclusiveToOutputs [] }
            objective
            polynomial

    check
        "no eligible parameters"
        (none.Status = NoEligibleParameters
         && none.TrialRequests = 0
         && none.Loss = initialLoss)

    let zeroBudget =
        NumericRefinement.refine
            compiled
            { NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss with
                MaxTrialRequests = 0 }
            objective
            polynomial

    check
        "zero budget"
        (zeroBudget.TrialRequests = 0
         && zeroBudget.Status = Unchanged
         && zeroBudget.Termination = RequestLimit)

    let plateau =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions CoordinateThenNelderMead 1.0)
            (ScalarLoss(fun _ -> 1.0))
            polynomial

    check
        "plateau does not drift"
        (plateau.Status = Unchanged
         && CgpBase.genomeConstants plateau.Genome = constants
         && plateau.TrialRequests <= 48)

    let nonFinite =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions (RandomSearch 1) 1.0)
            (ScalarLoss(fun _ -> nan))
            polynomial

    check
        "nonfinite cannot win"
        (nonFinite.Status = Unchanged
         && nonFinite.Trials
            |> Array.forall (fun trial -> trial.Disposition = RejectedNonFinite))

    let boundsOptions =
        { NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss with
            Bounds =
                fun _ value ->
                    { Lower = value - 0.01
                      Upper = value + 0.01
                      Scale = 1.0 } }

    let rejectedBounds =
        NumericRefinement.refine compiled boundsOptions objective polynomial

    check
        "rejected requests count"
        (rejectedBounds.Trials
         |> Array.exists (fun trial -> trial.Disposition = RejectedBounds))

    check "only in-bound evaluation" (rejectedBounds.EvaluatorCalls < rejectedBounds.TrialRequests)
    use cancelled = new CancellationTokenSource()
    cancelled.Cancel()

    let cancellation =
        NumericRefinement.refine
            compiled
            { NumericRefinement.defaultOptions (RandomSearch 1) initialLoss with
                CancellationToken = cancelled.Token }
            objective
            polynomial

    check
        "cancellation typed and safe"
        (cancellation.Status = Cancelled
         && cancellation.TrialRequests = 0
         && cancellation.Loss = initialLoss)

    let mutable propagated = false

    try
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions (RandomSearch 1) initialLoss)
            (ScalarLoss(fun _ -> raise (IO.IOException "test infrastructure")))
            polynomial
        |> ignore
    with :? IO.IOException ->
        propagated <- true

    check "infrastructure propagates" propagated
    let cache = Dictionary<string, float>()
    let mutable calculations = 0

    let cached (genome: Genome<float>) =
        // Test-owned exact cache; no dependency on the separate active-cache prototype.
        let key =
            Convert.ToHexString(CgpBase.genomeGenes genome |> Array.collect BitConverter.GetBytes)
            + ":"
            + Convert.ToHexString(CgpBase.genomeConstants genome |> Array.collect BitConverter.GetBytes)

        match cache.TryGetValue key with
        | true, loss -> loss
        | _ ->
            calculations <- calculations + 1
            let loss = NumericRefinement.evaluateLoss objective genome
            cache.Add(key, loss)
            loss

    let cachedRun =
        NumericRefinement.refine
            compiled
            (NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss)
            (ScalarLoss cached)
            polynomial

    check
        "cached uncached constants"
        (CgpBase.genomeConstants cachedRun.Genome = CgpBase.genomeConstants directed.Genome
         && cachedRun.Loss = directed.Loss)

    check
        "cache never bypasses requests"
        (cachedRun.TrialRequests = directed.TrialRequests
         && calculations <= cachedRun.EvaluatorCalls)

    for method' in [ RandomSearch 7819; CoordinateThenNelderMead; LevenbergMarquardt ] do
        let limited =
            NumericRefinement.refine
                compiled
                { NumericRefinement.defaultOptions method' initialLoss with
                    MaxTrialRequests = 1 }
                objective
                polynomial

        check "every solver obeys one-request budget" (limited.TrialRequests = 1 && limited.Termination = RequestLimit)

    use interrupted = new CancellationTokenSource()
    let mutable interruptedCalls = 0

    let interruptingObjective =
        ScalarLoss(fun genome ->
            interruptedCalls <- interruptedCalls + 1
            interrupted.Cancel()
            NumericRefinement.evaluateLoss objective genome)

    let interruptedResult =
        NumericRefinement.refine
            compiled
            { NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss with
                CancellationToken = interrupted.Token }
            interruptingObjective
            polynomial

    check
        "mid-refinement cancellation retains original"
        (interruptedResult.Status = Cancelled
         && interruptedResult.Loss = initialLoss
         && interruptedCalls = 1)

    use callbackCancelled = new CancellationTokenSource()

    let callbackResult =
        NumericRefinement.refine
            compiled
            { NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss with
                CancellationToken = callbackCancelled.Token }
            (ScalarLoss(fun _ ->
                callbackCancelled.Cancel()
                callbackCancelled.Token.ThrowIfCancellationRequested()
                0.0))
            polynomial

    check
        "callback cancellation is typed with complete evidence"
        (callbackResult.Status = Cancelled
         && callbackResult.TrialRequests = 1
         && callbackResult.Trials.Length = 1
         && callbackResult.Trials[0].Disposition = CancelledRequest)

    use lastCancelled = new CancellationTokenSource()

    let finalRequestResult =
        NumericRefinement.refine
            compiled
            { NumericRefinement.defaultOptions (RandomSearch 1) initialLoss with
                CancellationToken = lastCancelled.Token
                MaxTrialRequests = 1 }
            (ScalarLoss(fun _ ->
                lastCancelled.Cancel()
                0.0))
            polynomial

    check
        "last request cancellation cannot accept an improved child"
        (finalRequestResult.Status = Cancelled && finalRequestResult.Loss = initialLoss)

    printfn
        "PASS %d checks; directed loss %.12g, random %.12g, numerical LM %.12g, analytic LM %.12g. Requests: %d/%d/%d/%d."
        checks
        directed.Loss
        random.Loss
        lm.Loss
        lmJac.Loss
        directed.TrialRequests
        random.TrialRequests
        lm.TrialRequests
        lmJac.TrialRequests

    0
