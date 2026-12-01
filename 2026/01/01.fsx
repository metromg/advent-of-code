open System.IO

let filePath = "2026/01/input.txt"
let input = File.ReadAllLines filePath

let parseInput (input : string array) =
    input |> Array.map (fun x -> int x)

type FrequencyOrder =
    | MostFrequent
    | LeastFrequent

let rankByFrequency order ids =
    let counted = ids |> Array.countBy id
    let ordered =
        match order with
        | MostFrequent -> counted |> Array.sortByDescending snd
        | LeastFrequent -> counted |> Array.sortBy snd
    ordered |> Array.map fst

let result order input =
    input
    |> parseInput
    |> rankByFrequency order
    |> Array.take 3
    |> Array.reduce (*)

// Part 1
let result1 = result MostFrequent input
printfn "Product of three most common IDs is %i" result1

// Part 2
let result2 = result LeastFrequent input
printfn "Product of three least common IDs is %i" result2