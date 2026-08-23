#load "SetEnv.fsx"

open System
open System.Threading
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun

// Fit f(x) = x^3 - 2x + 10 with a reproducible population search.
let primitives: Func<float>[] =
    [| { Key = "add"
         F = (fun (xs: float[]) -> xs.[0] + xs.[1])
         Arity = 2
         Desc = "+" }
       { Key = "subtract"
         F = (fun (xs: float[]) -> xs.[0] - xs.[1])
         Arity = 2
         Desc = "-" }
       { Key = "multiply"
         F = (fun (xs: float[]) -> xs.[0] * xs.[1])
         Arity = 2
         Desc = "*" }
       { Key = "divide"
         F = (fun (xs: float[]) -> if xs.[1] = 0.0 then 0.0 else xs.[0] / xs.[1])
         Arity = 2
         Desc = "/" } |]

let specification =
    { NumInputs = 1
      NumNodes = 30
      NumOutputs = 1
      BackLevel = None
      FunctionTable = primitives
      Constants = Some(floatConsts 3 100.0) }

let testCases =
    [| 0.0, 10.0
       0.5, 9.125
       1.0, 9.0
       10.0, 990.0
       -5.0, -105.0
       17.0, 4889.0
       3.14, 34.679144 |]
    |> Array.map (fun (input, expected) ->
        { Inputs = [| input |]
          Expected = [| expected |] })

let squaredError (expected: float[]) (prediction: float[]) =
    let difference = expected.[0] - prediction.[0]
    difference * difference

let compiled = compile specification
let evaluator = createEvaluator compiled squaredError

let configuration: RunConfig<float> =
    { defaultRunConfig<float> 42 with
        Mu = 20
        Lambda = 40
        Mutation = SingleActive
        Crossover = NodeOnePoint 0.5
        Selection = ParetoLossAndComplexity
        TerminateWhen = Some(fun stats -> stats.BestLoss < 0.000001) }

let run () =
    run compiled configuration evaluator testCases CancellationToken.None None

let showBest () =
    let result = run ()
    printfn "Status: %A, loss: %.8f" result.Status result.Best.Loss
    printfn "%s" (printGenome compiled result.Best.Genome)
    result

showBest () |> ignore
