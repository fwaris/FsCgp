#load "SetEnv.fsx"

open System.Threading
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpRun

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
      Constants = Some(floatConsts 2 100.0) }

let squaredError (expected: float[]) (prediction: float[]) =
    let difference = expected.[0] - prediction.[0]
    difference * difference

let compiled = compile specification
let evaluate = createEvaluator compiled squaredError

let makeCases target =
    [| -3.0; -1.0; 0.0; 1.0; 2.0; 4.0 |]
    |> Array.map (fun input ->
        { Inputs = [| input |]
          Expected = [| target input |] })

let train label seed cases =
    let configuration: RunConfig<float> =
        { defaultRunConfig<float> seed with
            Mu = 12
            Lambda = 24
            MaxGenerations = 5000
            Mutation = SingleActive
            Crossover = Subgraph 0.35
            Selection = ParetoLossAndComplexity }

    let result = run compiled configuration evaluate cases CancellationToken.None None
    printfn "%s: loss %.6f after %d generations" label result.Best.Loss result.Generations
    result

// v4 keeps evaluations reproducible by treating each changed data regime as a
// new search. This replaces the former concurrent mutable-dataset runner.
let initial = train "x^2 + 1" 5001 (makeCases (fun x -> x * x + 1.0))

let updated =
    train "x^2 - 2x + 10" 5002 (makeCases (fun x -> x * x - 2.0 * x + 10.0))

printfn "%s" (printGenome compiled updated.Best.Genome)
