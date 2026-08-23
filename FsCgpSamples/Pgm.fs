open System.Threading
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun

let primitives =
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
    let error = expected.[0] - prediction.[0]
    error * error

[<EntryPoint>]
let main _ =
    let compiled = compile specification
    let evaluator = createEvaluator compiled squaredError

    let config: RunConfig<float> =
        { defaultRunConfig<float> 42 with
            Mu = 20
            Lambda = 40
            MaxGenerations = 10_000
            Mutation = SingleActive
            Crossover = NodeOnePoint 0.5
            Selection = ParetoLossAndComplexity
            TerminateWhen = Some(fun stats -> stats.BestLoss < 0.000001) }

    let result = run compiled config evaluator testCases CancellationToken.None None

    printfn
        "Status: %A, generations: %d, loss: %.8f, active nodes: %d"
        result.Status
        result.Generations
        result.Best.Loss
        result.Best.Complexity

    printfn "%s" (printGenome compiled result.Best.Genome)
    0
