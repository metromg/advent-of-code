open System.IO

let filePath = "2026/06/input.txt"
let input = File.ReadAllLines filePath

let parseInput (input : string array) =
    input
    |> Seq.collect (fun line ->
        let parts = line.Split '-'
        let light = parts[0] |> int

        parts[1].Split ','
        |> Seq.map int
        |> Seq.collect (fun neighbour -> [ light, neighbour; neighbour, light ])
    )
    |> Seq.groupBy fst
    |> Seq.map (fun (light, connections) -> light, connections |> Seq.map snd |> Set.ofSeq)
    |> Map.ofSeq

// Part 1
let removeOuterRing connections =
    let innerLights =
        connections
        |> Map.filter (fun _ neighbours -> neighbours |> Set.count = 4)
        |> Map.keys
        |> Set.ofSeq

    connections
    |> Map.filter (fun light _ -> innerLights |> Set.contains light)
    |> Map.map (fun _ neighbours -> Set.intersect neighbours innerLights)

let rec findMiddleLight connections =
    if Map.count connections = 1 then
        connections |> Map.keys |> Seq.exactlyOne
    else
        connections |> removeOuterRing |> findMiddleLight

let result1 =
    input
    |> parseInput
    |> findMiddleLight

printfn "Middle light: %i" result1

// Part 2 (Here I struggled and needed some help from AI)
let add (ax, ay) (bx, by) = ax + bx, ay + by
let subtract (ax, ay) (bx, by) = ax - bx, ay - by
let scale factor (x, y) = factor * x, factor * y
let divide divisor (x, y) = x / divisor, y / divisor
let cross (ax, ay) (bx, by) = ax * by - ay * bx

let distancesFrom (connections : Map<int, Set<int>>) start =
    let rec explore distances frontier distance =
        if Set.isEmpty frontier then
            distances
        else
            let distances = frontier |> Set.fold (fun reached light -> Map.add light distance reached) distances
            let nextFrontier =
                frontier
                |> Seq.collect (fun light -> connections[light])
                |> Set.ofSeq
                |> Set.filter (fun light -> not (Map.containsKey light distances))
            explore distances nextFrontier (distance + 1)
    explore Map.empty (Set.singleton start) 0

let gridPositions connections =
    let corners =
        connections
        |> Map.filter (fun _ neighbours -> Set.count neighbours = 2)
        |> Map.keys
        |> List.ofSeq
    let distancesFromCornerA = distancesFrom connections corners.Head
    let side =
        corners
        |> List.map (fun corner -> distancesFromCornerA[corner])
        |> List.filter (fun distance -> distance > 0)
        |> List.min
    let cornerB = corners |> List.find (fun corner -> distancesFromCornerA[corner] = side)
    let distancesFromCornerB = distancesFrom connections cornerB

    connections
    |> Map.map (fun light _ ->
        let fromA, fromB = distancesFromCornerA[light], distancesFromCornerB[light]
        (fromA - fromB + side) / 2, (fromA + fromB - side) / 2
    )

let placeOnAirfield (gridPositions : Map<int, int * int>) (light1Target, light2Target, light3Target) light =
    let firstAxis = subtract gridPositions[2] gridPositions[1]
    let secondAxis = subtract gridPositions[3] gridPositions[1]
    let targetFirstAxis = subtract light2Target light1Target
    let targetSecondAxis = subtract light3Target light1Target
    let determinant = cross firstAxis secondAxis

    let offset = subtract gridPositions[light] gridPositions[1]
    let amountOfFirstAxis = cross offset secondAxis
    let amountOfSecondAxis = cross firstAxis offset

    add (scale amountOfFirstAxis targetFirstAxis) (scale amountOfSecondAxis targetSecondAxis)
    |> divide determinant
    |> add light1Target

let result2 =
    input
    |> parseInput
    |> gridPositions
    |> fun positions -> placeOnAirfield positions ((47, 30), (29, 59), (56, 35)) 2026

printfn "Coordinates of 2026: %i,%i" (fst result2) (snd result2)