module FsCgp.Numerics.Example

open FsCgp
open FsCgp.Numerics

// A small explicit (1+4) loop shows the integration point without changing
// CgpRun or letting numerical proposals bypass authoritative evaluation.
let functions: Func<float>[] =
    [| { Key = "id"
         Arity = 1
         F = (fun x -> x[0])
         Desc = "identity" }
       { Key = "add"
         Arity = 2
         F = (fun x -> x[0] + x[1])
         Desc = "add" }
       { Key = "mul"
         Arity = 2
         F = (fun x -> x[0] * x[1])
         Desc = "multiply" } |]

let compiled =
    CgpBase.compile
        { NumInputs = 1
          NumOutputs = 1
          NumNodes = 12
          BackLevel = None
          FunctionTable = functions
          Constants = Some(CgpBase.floatConsts 4 1.0) }

let run (enabled: bool) : float * int * int * int =
    let rng = RandomSource 7819
    let inputs = [| for i in -10 .. 10 -> float i / 5.0 |]
    let mutable actualEvaluations = 0
    let mutable numericCalls = 0
    let mutable refinements = 0

    let loss genome =
        actualEvaluations <- actualEvaluations + 1

        inputs
        |> Array.averageBy (fun x ->
            let predicted = CgpBase.evalGenome compiled genome [| x |] |> Array.head
            pown (predicted - (2.0 * x + 1.0)) 2)

    let first = CgpBase.randomGenome compiled rng
    let mutable parent = first, loss first

    for generation in 1..128 do
        let parentGenome, _ = parent

        let children =
            Array.init 4 (fun _ -> CgpBase.mutate rng SingleActive compiled parentGenome)
        // Select the first eligible child BEFORE comparing child fitness.
        let selected =
            if enabled && generation % 8 = 0 then
                children
                |> Array.tryFindIndex (fun child ->
                    NumericRefinement.eligibleSlots compiled AllActive child |> Array.isEmpty |> not)
            else
                None

        let evaluated =
            children
            |> Array.mapi (fun index child ->
                let initialLoss = loss child

                if selected = Some index then
                    let options = NumericRefinement.defaultOptions CoordinateThenNelderMead initialLoss

                    let result =
                        NumericRefinement.refine compiled options (NumericRefinement.scalarLoss loss) child

                    refinements <- refinements + 1
                    numericCalls <- numericCalls + result.EvaluatorCalls
                    result.Genome, result.Loss
                else
                    child, initialLoss)
        // Including the incumbent makes replacement elitist; stable order preserves ties.
        parent <- Array.append [| parent |] evaluated |> Array.minBy snd

    snd parent, actualEvaluations, numericCalls, refinements

[<EntryPoint>]
let main _ =
    for enabled in [ false; true ] do
        let loss, calls, numericCalls, refinements = run enabled

        printfn
            "refinement=%b generations=128 loss=%.12g actualEvaluations=%d numericCallbacks=%d refinementSessions=%d"
            enabled
            loss
            calls
            numericCalls
            refinements

    printfn
        "Same initial seed and nominal generations; additional numerical evaluations are NOT free. This is an integration demonstration, not an equal-compute benchmark."

    0
