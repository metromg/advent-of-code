open System.IO

let filePath = "2026/03/input.txt"
let input = File.ReadAllLines filePath

let parseInput (input : string array) =
    input
    |> Seq.indexed
    |> Seq.collect (fun (row, line) ->
        line
        |> Seq.indexed
        |> Seq.filter (fun (_, cell) -> cell = '#')
        |> Seq.map (fun (column, _) -> row, column)
    )
    |> Set.ofSeq

let directionBetween (fromRow, fromColumn) (toRow, toColumn) =
    toRow - fromRow, toColumn - fromColumn

let rotateQuarterTurn (rowStep, columnStep) =
    columnStep, -rowStep

let move (row, column) (rowStep, columnStep) =
    row + rowStep, column + columnStep

let countSquares isCountedSide positions =
    let completesSquare (sideStart, sideEnd) =
        let towardsOppositeSide = directionBetween sideStart sideEnd |> rotateQuarterTurn
        let sideStartTowardsOppositeSide = move sideStart towardsOppositeSide
        let sideEndTowardsOppositeSide = move sideEnd towardsOppositeSide
        positions |> Set.contains sideStartTowardsOppositeSide && positions |> Set.contains sideEndTowardsOppositeSide
    
    Seq.allPairs positions positions
    |> Seq.filter (fun (sideStart, sideEnd) -> directionBetween sideStart sideEnd |> isCountedSide)
    |> Seq.filter completesSquare
    |> Seq.length

// Part 1
let pointsStraightRight (rowStep, columnStep) = rowStep = 0 && columnStep > 0

let result1 = input |> parseInput |> countSquares pointsStraightRight
printfn "Number of squares: %i" result1

// Part 2
let pointsRightAndNotUp (rowStep, columnStep) = rowStep >= 0 && columnStep > 0

let result2 = input |> parseInput |> countSquares pointsRightAndNotUp
printfn "Number of any rotation squares: %i" result2