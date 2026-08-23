#load "SetEnv.fsx"

open System.IO
open FsCgp
open FsCgp.CgpBase
open FsCgp.CgpSer

let primitives: Func<float>[] =
    [| { Key = "add"
         F = (fun (xs: float[]) -> xs.[0] + xs.[1])
         Arity = 2
         Desc = "+" }
       { Key = "multiply"
         F = (fun (xs: float[]) -> xs.[0] * xs.[1])
         Arity = 2
         Desc = "*" } |]

let specification =
    { NumInputs = 1
      NumNodes = 12
      NumOutputs = 1
      BackLevel = None
      FunctionTable = primitives
      Constants = Some(floatConsts 2 100.0) }

let compiled = compile specification
let original = randomGenome compiled (RandomSource 4001)
let writer = new StringWriter()
saveGenome writer compiled original
let document = writer.ToString()
let reader = new StringReader(document)

match loadGenome<float> reader compiled with
| Error message -> failwith message
| Ok restored ->
    if
        genomeGenes original <> genomeGenes restored
        || genomeConstants original <> genomeConstants restored
    then
        failwith "The restored genome does not match the original."

    printfn "Round-tripped a genome through %d bytes of validated JSON." document.Length
