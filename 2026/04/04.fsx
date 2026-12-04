open System.IO

let filePath = "2026/04/input.txt"
let input = File.ReadAllLines filePath

type Color = Red | Orange | Yellow | Green | Blue | Violet

let parseInput (input : string array) =
    input
    |> Seq.map (fun line ->
        line 
        |> Seq.map (fun c ->
            match c with
            | 'r' -> Some Red
            | 'o' -> Some Orange
            | 'y' -> Some Yellow
            | 'g' -> Some Green
            | 'b' -> Some Blue
            | 'v' -> Some Violet
            | '?' -> None
            | _ -> failwith "Failed to parse input"
        )
    )

let canBePrintedWith barcode instructionCount =
    barcode
    |> Seq.indexed
    |> Seq.groupBy (fun (position, _) -> position % instructionCount)
    |> Seq.forall (fun (_, positionsOfInstruction) ->
        positionsOfInstruction
        |> Seq.choose snd
        |> Seq.distinct
        |> Seq.length <= 1
    )

let minInstructions barcode =
    let barcodeLength = barcode |> Seq.length
    [ 1 .. barcodeLength ]
    |> Seq.find (canBePrintedWith barcode)

// Part 1
let result1 =
    input
    |> parseInput
    |> Seq.sumBy minInstructions

printfn "Min number of instructions: %i" result1

// Part 2
let result2 =
    input
    |> parseInput
    |> Seq.concat
    |> minInstructions
    
printfn "Min number of instructions for long barcode: %i" result2