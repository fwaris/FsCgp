#load "SetEnv.fsx"

open FsCgp
open FsCgp.CgpBase

let primitives: Func<int>[] =
    [| { Key = "and"
         F = (fun (xs: int[]) -> xs.[0] &&& xs.[1])
         Arity = 2
         Desc = "AND" }
       { Key = "and-not"
         F = (fun (xs: int[]) -> (~~~xs.[0]) &&& xs.[1])
         Arity = 2
         Desc = "AND NOT" }
       { Key = "xor"
         F = (fun (xs: int[]) -> xs.[0] ^^^ xs.[1])
         Arity = 2
         Desc = "XOR" }
       { Key = "or"
         F = (fun (xs: int[]) -> xs.[0] ||| xs.[1])
         Arity = 2
         Desc = "OR" } |]

let specification =
    { NumInputs = 4
      NumOutputs = 4
      NumNodes = 10
      BackLevel = None
      FunctionTable = primitives
      Constants = Some(intConsts 1 1000) }

let compiled = compile specification
let input = [| 0; 1; 0; 1 |]
let mutationRng = RandomSource 1002
let mutable genome = randomGenome compiled (RandomSource 1001)

for _ in 1..1_000 do
    genome <- mutate mutationRng (Point 0.10) compiled genome
    let reference = evalGenome compiled genome input
    let optimized = evaluator compiled genome input

    if reference <> optimized then
        failwithf "Reference and optimized evaluators disagree: %A <> %A" reference optimized

printfn "Verified 1,000 integer genomes; final output: %A" (evalGenome compiled genome input)
