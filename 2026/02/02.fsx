open System.IO

let filePath = "2026/02/input.txt"
let input = File.ReadAllText filePath

type Position = Red | Orange | Yellow | Green | Blue | Violet

let pattern = [| Red ; Orange ; Yellow ; Green ; Blue ; Violet |]

let parseInput (input : string) =
    input
    |> Seq.map (fun c ->
        match c with
        | 'r' -> Red
        | 'o' -> Orange
        | 'y' -> Yellow
        | 'g' -> Green
        | 'b' -> Blue
        | 'v' -> Violet
        | _ -> failwith "Failed to parse input"
    )
    |> Array.ofSeq

let withStartPos startPos path =
    path |> Array.insertAt 0 startPos

let distance current next =
    let patternLength = pattern |> Array.length

    let currentIndex = pattern |> Array.findIndex (fun x -> x = current)
    let nextIndex = pattern |> Array.findIndex (fun x -> x = next)
    
    (nextIndex - currentIndex + patternLength - 1) % patternLength + 1

let totalDistance path =
    path
    |> Array.pairwise
    |> Array.sumBy (fun (current, next) -> distance current next)

// Part 1
let result1 =
    input
    |> parseInput
    |> withStartPos Red
    |> totalDistance

printfn "Robot traveled a total distance of %i" result1

// Part 2
let result2 =
    input
    |> parseInput
    |> Array.sortByDescending (distance Red)
    |> withStartPos Red
    |> totalDistance

printfn "Robot traveled a long total distance of %i" result2