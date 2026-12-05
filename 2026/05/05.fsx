open System
open System.IO

let filePath = "2026/05/input.txt"
let input = File.ReadAllText filePath

type Button =
    | Append of string
    | Multiply of int
    | Divide of int
    | Replace of string * string
    | Octal
    | Backspace

let parseInput (input : string) =
    input.Split ' '
    |> Seq.map (fun button ->
        match button.Trim('[', ']') with
        | "oct" -> Octal
        | "bksp" -> Backspace
        | content when content.StartsWith '*' -> Multiply (int content[1..])
        | content when content.StartsWith '/' -> Divide (int content[1..])
        | content when content.Contains "->" ->
            let replacement = content.Split "->"
            Replace (replacement[0], replacement[1])
        | digits -> Append digits
    )

let press display button =
    let newDisplay =
        match button with
        | Append digits -> string display + digits |> int
        | Multiply factor -> display * factor
        | Divide divisor -> display / divisor
        | Replace (oldDigits, newDigits) -> (string display).Replace(oldDigits, newDigits) |> int
        | Octal -> Convert.ToString(display, 8) |> int
        | Backspace -> display / 10
    if newDisplay > 9999 then display else newDisplay

let reachableDisplaysAfterEachPress buttons =
    let pressEveryButton displays =
        Seq.allPairs displays buttons
        |> Seq.map (fun (display, button) -> press display button)
        |> Set.ofSeq

    (Set.singleton 0, Set.singleton 0)
    |> Seq.unfold (fun (reached, newlyReached) ->
        if Set.isEmpty newlyReached then
            None
        else
            let discovered = Set.difference (pressEveryButton newlyReached) reached
            Some (reached, (Set.union reached discovered, discovered))
    )

// Part 1
let pressLimit = 3
let result1 =
    input
    |> parseInput
    |> reachableDisplaysAfterEachPress
    |> Seq.truncate (pressLimit + 1)
    |> Seq.last
    |> Seq.sum

printfn "Sum of 3 button presses: %i" result1

// Part 2
let result2 =
    input
    |> parseInput
    |> reachableDisplaysAfterEachPress
    |> Seq.last
    |> Seq.sum

printfn "Sum of four-digit button presses: %i" result2