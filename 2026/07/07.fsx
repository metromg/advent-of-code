open System.IO

let filePath = "2026/07/input.txt"
let input = File.ReadAllLines filePath

type LocationInstruction =
    | Absolute of int * int
    | Relative of int * int * string
    | Between of string * string

let parseInput (input : string array) =
    input
    |> Seq.map (fun line ->
        let parts = line.Split "is"
        let location = parts.[0].Trim()
        let instruction = parts.[1].Trim()
        match instruction with
        | content when content.Contains "from" ->
            let contentParts = content.Split "from"
            let coordinates = contentParts.[0].Split "," |> Array.map int
            let origin = contentParts.[1].Trim()
            location, Relative (coordinates.[0], coordinates.[1], origin)
        | content when content.Contains "between" ->
            let contentParts = content.Replace("between", "").Split "and"
            location, Between (contentParts.[0].Trim(), contentParts.[1].Trim())
        | content ->
            let contentParts = content.Replace("at", "").Split "," |> Array.map int
            location, Absolute (contentParts.[0], contentParts.[1])
    )
    |> Map.ofSeq

let rec find location instructions =
    printfn "Location %s" location
    let instruction = instructions |> Map.find location
    match instruction with
    | Absolute (x, y) ->
        x, y
    | Relative (x, y, origin) ->
        let originX, originY = instructions |> find origin
        originX + x, originY + y
    | Between (a, b) ->
        let ax, ay = instructions |> find a
        let bx, by = instructions |> find b
        (ax + bx) / 2, (ay + by) / 2

// Part 1
let sx, sy =
    input
    |> parseInput
    |> find "SHOVEL"

printfn "The shovel is at %i,%i" sx sy

// Didn't have time for part 2 yet...