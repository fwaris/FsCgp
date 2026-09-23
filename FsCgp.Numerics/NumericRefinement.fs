namespace FsCgp.Numerics

open System
open System.Threading
open FsCgp
open MathNet.Numerics.LinearAlgebra
open MathNet.Numerics.Optimization

/// Shared constants are optimized once. Exclusive scopes protect every unselected output.
type ParameterScope =
    | AllActive
    | ExclusiveToOutputs of int list

type ParameterBounds =
    { Lower: float
      Upper: float
      Scale: float }

type RefinementMethod =
    | RandomSearch of seed: int
    | CoordinateThenNelderMead
    | LevenbergMarquardt

type WeightedLeastSquaresProblem =
    {
        Targets: float[]
        Weights: float[]
        Predict: Genome<float> -> float[]
        /// Rows are observations; columns correspond to the supplied ordered constant slots.
        Jacobian: (Genome<float> -> int[] -> float[][]) option
    }

type RefinementObjective =
    | ScalarLoss of (Genome<float> -> float)
    | WeightedLeastSquares of WeightedLeastSquaresProblem

type RefinementOptions =
    {
        Method: RefinementMethod
        Scope: ParameterScope
        MaxTrialRequests: int
        /// Previously evaluated authoritative loss. The starting point consumes no additional request.
        InitialLoss: float
        Bounds: int -> float -> ParameterBounds
        CancellationToken: CancellationToken
    }

type TrialDisposition =
    | Evaluated
    | RejectedNonFinite
    | RejectedBounds
    | JacobianEvaluated
    | CancelledRequest

type TrialEvidence =
    { Request: int
      Phase: string
      Values: float[]
      Loss: float option
      Disposition: TrialDisposition }

type RefinementStatus =
    | Improved
    | Unchanged
    | NoEligibleParameters
    | Cancelled

type RefinementTermination =
    | SolverFinished
    | RequestLimit
    | CancellationRequested
    | NoParameters

type RefinementResult =
    {
        Genome: Genome<float>
        Loss: float
        InitialLoss: float
        Status: RefinementStatus
        Termination: RefinementTermination
        ParameterSlots: int[]
        TrialRequests: int
        /// Callback invocations; actual underlying calculations depend on the caller's cache.
        EvaluatorCalls: int
        JacobianCalls: int
        Trials: TrialEvidence[]
    }

module NumericRefinement =
    exception private RequestLimitReached
    exception private RefinementCancelled

    let defaultBounds (_slot: int) (value: float) : ParameterBounds =
        let scale = max 1.0 (abs value)

        { Lower = value - 2.0 * scale
          Upper = value + 2.0 * scale
          Scale = scale }

    let defaultOptions (method': RefinementMethod) (initialLoss: float) : RefinementOptions =
        { Method = method'
          Scope = AllActive
          MaxTrialRequests = 48
          InitialLoss = initialLoss
          Bounds = defaultBounds
          CancellationToken = CancellationToken.None }

    let scalarLoss (evaluate: Genome<float> -> float) : RefinementObjective = ScalarLoss evaluate

    let fromEvaluator (evaluate: Evaluator<float>) (cases: TestCase<float>[]) : RefinementObjective =
        ScalarLoss(evaluate cases)

    let weightedLeastSquares (problem: WeightedLeastSquaresProblem) : RefinementObjective = WeightedLeastSquares problem

    let private validateProblem (problem: WeightedLeastSquaresProblem) : unit =
        if
            isNull problem.Targets
            || isNull problem.Weights
            || problem.Targets.Length = 0
            || problem.Targets.Length <> problem.Weights.Length
        then
            invalidArg (nameof problem) "Targets and weights must be nonempty arrays with equal lengths."

        if problem.Targets |> Array.exists (Double.IsFinite >> not) then
            invalidArg (nameof problem) "Targets must be finite."

        if
            problem.Weights
            |> Array.exists (fun value -> not (Double.IsFinite value) || value < 0.0)
        then
            invalidArg (nameof problem) "Weights must be finite and nonnegative."

        let total = Array.sum problem.Weights

        if total <= 0.0 || not (Double.IsFinite total) then
            invalidArg (nameof problem) "Weights must have a positive finite sum."

    let private predictionLoss (problem: WeightedLeastSquaresProblem) (predictions: float[]) : float =
        if isNull predictions || predictions.Length <> problem.Targets.Length then
            invalidOp "The prediction callback returned the wrong observation count."

        Array.map3
            (fun prediction target weight -> weight * pown (prediction - target) 2)
            predictions
            problem.Targets
            problem.Weights
        |> Array.sum
        |> fun total -> total / Array.sum problem.Weights

    /// Calculates an authoritative starting loss; callers may reuse an already verified result instead.
    let evaluateLoss (objective: RefinementObjective) (genome: Genome<float>) : float =
        match objective with
        | ScalarLoss evaluate -> evaluate genome
        | WeightedLeastSquares problem ->
            validateProblem problem
            predictionLoss problem (problem.Predict genome)

    /// Actual primitive arities determine reachability; unused operands and constants are ignored.
    let eligibleSlots (compiled: CompiledSpec<float>) (scope: ParameterScope) (genome: Genome<float>) : int[] =
        CgpBase.validateGenome compiled genome
        let genes = CgpBase.genomeGenes genome

        let slotsForOutput output =
            let rec visit source (visited: Set<int>) (slots: Set<int>) =
                if CgpBase.isInput compiled source || visited.Contains source then
                    visited, slots
                else
                    let visited = visited.Add source
                    let offset = CgpBase.genomeOffset compiled source
                    let functionId = genes[offset]

                    if CgpBase.isConstant compiled functionId then
                        visited, slots.Add genes[offset + 1]
                    else
                        [ 0 .. compiled.FtbleWithConst[functionId].Arity - 1 ]
                        |> List.fold
                            (fun (seen, found) operand -> visit genes[offset + 1 + operand] seen found)
                            (visited, slots)

            visit genes[compiled.OutputOffset + output] Set.empty Set.empty |> snd

        let outputs = Set.ofList [ 0 .. compiled.Spec.NumOutputs - 1 ]

        let union selected =
            selected |> Seq.map slotsForOutput |> Set.unionMany

        match scope with
        | AllActive -> union outputs |> Set.toArray
        | ExclusiveToOutputs selected ->
            let selected = Set.ofList selected

            if not (Set.isSubset selected outputs) then
                invalidArg (nameof scope) "Output index is outside the compiled specification."

            Set.difference (union selected) (union (Set.difference outputs selected))
            |> Set.toArray

    /// Refines numerical slots only. Predicted/surrogate losses must never be supplied here.
    /// Request accounting includes duplicates, rejected proposals, and supplied Jacobian calls.
    let refine
        (compiled: CompiledSpec<float>)
        (options: RefinementOptions)
        (objective: RefinementObjective)
        (genome: Genome<float>)
        : RefinementResult =
        if options.MaxTrialRequests < 0 then
            invalidArg (nameof options) "Trial request limit cannot be negative."

        if not (Double.IsFinite options.InitialLoss) then
            invalidArg (nameof options) "Initial authoritative loss must be finite."

        match objective with
        | WeightedLeastSquares problem -> validateProblem problem
        | ScalarLoss _ when options.Method = LevenbergMarquardt ->
            invalidArg (nameof objective) "Levenberg-Marquardt requires weighted least squares."
        | _ -> ()

        let slots = eligibleSlots compiled options.Scope genome
        let genes = CgpBase.genomeGenes genome
        let originalConstants = CgpBase.genomeConstants genome
        let initial = slots |> Array.map (fun slot -> originalConstants[slot])

        if initial |> Array.exists (Double.IsFinite >> not) then
            invalidArg (nameof genome) "Active constants must be finite."

        let bounds = Array.map2 (fun slot value -> options.Bounds slot value) slots initial

        for index in 0 .. bounds.Length - 1 do
            let bound = bounds[index]

            if
                not (
                    Double.IsFinite bound.Lower
                    && Double.IsFinite bound.Upper
                    && Double.IsFinite bound.Scale
                )
                || bound.Lower >= bound.Upper
                || bound.Scale <= 0.0
                || initial[index] < bound.Lower
                || initial[index] > bound.Upper
            then
                invalidArg
                    (nameof options)
                    "Each parameter requires finite ordered bounds, a positive scale, and a starting value inside its bounds."

        let create values =
            let constants = Array.copy originalConstants
            Array.iter2 (fun slot value -> constants[slot] <- value) slots values

            match CgpBase.tryCreateGenome compiled genes constants with
            | Ok candidate -> candidate
            | Error reason -> invalidOp $"Constant-only refinement produced an invalid genome: {reason}"

        let mutable requests = 0
        let mutable evaluatorCalls = 0
        let mutable jacobianCalls = 0
        let mutable bestLoss = options.InitialLoss
        let mutable bestValues = Array.copy initial
        let trials = ResizeArray<TrialEvidence>()

        let mutable pendingRequest: (string * float[]) option = None

        let nextRequest phase values =
            if options.CancellationToken.IsCancellationRequested then
                raise RefinementCancelled

            if requests >= options.MaxTrialRequests then
                raise RequestLimitReached

            requests <- requests + 1
            pendingRequest <- Some(phase, Array.copy values)

        let disposition values =
            if values |> Array.exists (Double.IsFinite >> not) then
                Some RejectedNonFinite
            elif Array.exists2 (fun value bound -> value < bound.Lower || value > bound.Upper) values bounds then
                Some RejectedBounds
            else
                None

        let record phase values loss outcome =
            trials.Add
                { Request = requests
                  Phase = phase
                  Values = Array.copy values
                  Loss = loss
                  Disposition = outcome }

        let evaluate phase values =
            nextRequest phase values

            match disposition values with
            | Some rejected ->
                record phase values None rejected
                1e100, None
            | None ->
                evaluatorCalls <- evaluatorCalls + 1
                let candidate = create values

                let loss, predictions =
                    match objective with
                    | ScalarLoss evaluator -> evaluator candidate, None
                    | WeightedLeastSquares problem ->
                        let predictions = problem.Predict candidate
                        predictionLoss problem predictions, Some predictions

                if Double.IsFinite loss then
                    record phase values (Some loss) Evaluated

                    if loss < bestLoss then
                        bestLoss <- loss
                        bestValues <- Array.copy values

                    loss, predictions
                else
                    record phase values None RejectedNonFinite
                    1e100, None

        let vector (values: float[]) = Vector<float>.Build.DenseOfArray values
        let mutable termination = SolverFinished

        if options.CancellationToken.IsCancellationRequested then
            termination <- CancellationRequested
        elif slots.Length = 0 then
            termination <- NoParameters
        else
            try
                match options.Method with
                | RandomSearch seed ->
                    let random = Random seed

                    for _ in 1 .. options.MaxTrialRequests do
                        let values =
                            bounds
                            |> Array.map (fun bound -> bound.Lower + random.NextDouble() * (bound.Upper - bound.Lower))

                        evaluate "random" values |> ignore

                    termination <- RequestLimit
                | CoordinateThenNelderMead ->
                    // All coordinate proposals are anchored to the initial point, not a changing incumbent.
                    for index in 0 .. slots.Length - 1 do
                        for offset in [| 0.25; -0.25; 1.0; -1.0 |] do
                            let values = Array.copy initial
                            values[index] <- values[index] + offset * bounds[index].Scale
                            evaluate "coordinate" values |> ignore

                    let objective =
                        ObjectiveFunction.Value(
                            System.Func<Vector<float>, float>(fun point ->
                                evaluate "nelder-mead" (point.ToArray()) |> fst)
                        )

                    let solver = NelderMeadSimplex(1e-10, Int32.MaxValue)

                    solver.FindMinimum(
                        objective,
                        vector bestValues,
                        vector (bounds |> Array.map (fun bound -> 0.25 * bound.Scale))
                    )
                    |> ignore
                | LevenbergMarquardt ->
                    let problem =
                        match objective with
                        | WeightedLeastSquares problem -> problem
                        | _ -> failwith "Unreachable objective."

                    let x = vector (Array.init problem.Targets.Length float)
                    let y = vector problem.Targets

                    let weights =
                        vector (problem.Weights |> Array.map (fun weight -> weight / Array.sum problem.Weights))

                    let predict =
                        System.Func<Vector<float>, Vector<float>, Vector<float>>(fun point _ ->
                            match evaluate "levenberg-marquardt" (point.ToArray()) |> snd with
                            | Some predictions -> vector predictions
                            | None -> vector (Array.create problem.Targets.Length 1e50))

                    let model =
                        match problem.Jacobian with
                        | None -> ObjectiveFunction.NonlinearModel(predict, x, y, weights, 2)
                        | Some jacobian ->
                            let derivative =
                                System.Func<Vector<float>, Vector<float>, Matrix<float>>(fun point _ ->
                                    let values = point.ToArray()
                                    nextRequest "jacobian" values

                                    match disposition values with
                                    | Some rejected ->
                                        record "jacobian" values None rejected
                                        Matrix<float>.Build.Dense(problem.Targets.Length, slots.Length, 0.0)
                                    | None ->
                                        jacobianCalls <- jacobianCalls + 1
                                        let rows = jacobian (create values) (Array.copy slots)

                                        if
                                            isNull rows
                                            || rows.Length <> problem.Targets.Length
                                            || rows
                                               |> Array.exists (fun row ->
                                                   isNull row
                                                   || row.Length <> slots.Length
                                                   || row |> Array.exists (Double.IsFinite >> not))
                                        then
                                            invalidOp
                                                "The Jacobian callback returned invalid dimensions or non-finite values."

                                        record "jacobian" values None JacobianEvaluated
                                        Matrix<float>.Build.DenseOfRowArrays rows)

                            ObjectiveFunction.NonlinearModel(predict, derivative, x, y, weights)

                    let solver = LevenbergMarquardtMinimizer(1e-3, 1e-12, 1e-12, 1e-12, Int32.MaxValue)

                    solver.FindMinimum(
                        model,
                        initial,
                        bounds |> Array.map _.Lower,
                        bounds |> Array.map _.Upper,
                        bounds |> Array.map _.Scale,
                        Array.create slots.Length false
                    )
                    |> ignore
            with
            | RequestLimitReached -> termination <- RequestLimit
            | RefinementCancelled -> termination <- CancellationRequested
            | :? OperationCanceledException when options.CancellationToken.IsCancellationRequested ->
                if trials.Count < requests then
                    pendingRequest
                    |> Option.iter (fun (phase, values) -> record phase values None CancelledRequest)

                termination <- CancellationRequested

        if options.CancellationToken.IsCancellationRequested then
            termination <- CancellationRequested

        let tolerance = 1e-8 * max 1.0 (abs options.InitialLoss)

        let improved =
            termination <> CancellationRequested
            && bestLoss < options.InitialLoss - tolerance

        { Genome =
            if improved then
                create bestValues
            else
                CgpBase.copyGenome genome
          Loss = if improved then bestLoss else options.InitialLoss
          InitialLoss = options.InitialLoss
          Status =
            if termination = CancellationRequested then Cancelled
            elif slots.Length = 0 then NoEligibleParameters
            elif improved then Improved
            else Unchanged
          Termination = termination
          ParameterSlots = slots
          TrialRequests = requests
          EvaluatorCalls = evaluatorCalls
          JacobianCalls = jacobianCalls
          Trials = trials.ToArray() }
