#load "SetEnv.fsx"

open FsCgp
open FsCgp.CgpBase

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
      Constants = Some(floatConsts 1 100.0) }

let compiled = compile specification
let genome = randomGenome compiled (RandomSource 3001)

printfn "%s" (printGenome compiled genome)
