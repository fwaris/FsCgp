#load "SetEnv.fsx"

open System
open System.IO
open System.Text
open FsCgp
open FsCgp.CgpBase

let primitiveFunctions: ((float[] -> float) * string)[] =
    [| (fun (xs: float[]) -> xs.[0]), "x"
       (fun (xs: float[]) -> xs.[1]), "y"
       (fun (xs: float[]) -> sqrt (abs (xs.[0] + xs.[1]))), "sqrt(abs(x+y))"
       (fun (xs: float[]) -> sqrt (abs (xs.[0] - xs.[1]))), "sqrt(abs(x-y))"
       (fun (xs: float[]) -> 255.0 * abs (sin ((xs.[0] + xs.[1]) / 20.0))), "sin"
       (fun (xs: float[]) -> 255.0 * abs (cos ((xs.[0] - xs.[1]) / 20.0))), "cos"
       (fun (xs: float[]) -> abs (xs.[0] * xs.[1]) / 255.0), "xy/255"
       (fun (xs: float[]) -> if xs.[1] = 0.0 then xs.[0] else xs.[0] / xs.[1]), "x/y" |]

let primitives: Func<float>[] =
    primitiveFunctions
    |> Array.mapi (fun index (implementation, description) ->
        { Key = $"art-{index}"
          F = implementation
          Arity = 2
          Desc = description })

let specification =
    { NumInputs = 2
      NumNodes = 30
      NumOutputs = 3
      BackLevel = None
      FunctionTable = primitives
      Constants = Some(floatConsts 2 255.0) }

let compiled = compile specification
let genome = randomGenome compiled (RandomSource 6001)
let evaluate = evaluator compiled genome

let toChannel value =
    if Double.IsNaN value || Double.IsInfinity value then
        0
    else
        int (abs value % 256.0)

let size = 128
let imageFileName = "fscgp-art-" + Guid.NewGuid().ToString("N") + ".ppm"
let outputPath = Path.Combine(Path.GetTempPath(), imageFileName)

let writeImage () =
    use writer = new StreamWriter(outputPath, false, Encoding.ASCII)
    writer.WriteLine "P3"
    writer.WriteLine $"{size} {size}"
    writer.WriteLine "255"

    for y in 0 .. size - 1 do
        for x in 0 .. size - 1 do
            let colour = evaluate [| float x; float y |] |> Array.map toChannel
            writer.WriteLine $"{colour.[0]} {colour.[1]} {colour.[2]}"

writeImage ()
printfn "Wrote deterministic CGP art to %s" outputPath
