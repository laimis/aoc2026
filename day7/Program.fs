let input = System.IO.File.ReadAllLines("input.txt")

let sampleInput = [|
    "A is at 10606,13707"
    "B is +17,-161 from A"
    "C is -91,+60 from D"
    "E is at 10379,13888"
    "G is +0,-0 from H"
    "SHOVEL is between F and C"
    "F is at 9960,13817"
    "D is between E and B"
|]

type Position = { X: int; Y: int }

type Instruction =
    | At of string * Position
    | Offset of string * int * int * string
    | Between of string * string * string

let parseInstructionString (input:string) =
    let split = input.Split(" ")
    match split[2] with
    | "at" -> 
        match split[3].Split "," with
        | [|x; y|] -> At (split[0], {X=x |> int; Y = y |> int})
        | _ -> failwithf "Unexpected AT coordinate format %s" input

    | "between" ->
        match split.Length with
        | 6 -> Between (split[0], split[3], split[5])
        | _ -> failwithf "Unexpected BETWEEN format %s" input

    | _ -> // otherwise expect offset

        match split[3] with
        | "from" when split.Length = 5 -> 
            match split[2].Split "," with
            | [|x; y|] -> Offset (split[0], x |> int, y |> int, split[4])
            | _ -> failwithf "Unexpected coordinate format %s" input
        | _ -> failwithf "Unexpected format %s" input

let instructions =
    input |> Array.map parseInstructionString

printfn "Parsed %i instructions" instructions.Length

// now I need to find relevant instructions, which is basically from each existing instruction
// return an array of points that matter

// build a map that's basically locations and instructions
let map =
    instructions 
    |> Seq.map(fun i -> 
        match i with
        | At (name,_) -> name, i
        | Between (name, _, _) -> name, i
        | Offset (name, _, _, _) -> name, i
    )
    |> Map.ofSeq

let travelingQueue = System.Collections.Generic.Queue<string>()
travelingQueue.Enqueue "SHOVEL"

let visitedSet = System.Collections.Generic.HashSet<string>()

while travelingQueue.Count > 0 do
    let currentLocation = travelingQueue.Dequeue()

    visitedSet.Add currentLocation |> ignore
    // process the current location here

    match map[currentLocation] with
    | At (_,_) -> ()
    | Between (_, point1, point2) ->
        travelingQueue.Enqueue point1
        travelingQueue.Enqueue point2

    | Offset (_, _, _, point) -> 
        travelingQueue.Enqueue point

printfn "Visited locations: %A" visitedSet


let prunedMap = 
    map 
    |> Map.filter (fun key _ -> visitedSet.Contains key)

let shovelPosition = prunedMap["SHOVEL"]

let rec coordinatesOfPoint (mapInstance:Map<string, Instruction>) (point: string) =
    match mapInstance.ContainsKey point with
    | false -> Error (sprintf "Point %s not found in map" point)
    | true ->
        match mapInstance[point] with
        | At (_, position) -> 
            Ok position
        | Offset (_, xOffset, yOffset, fromPoint) -> 
            fromPoint
            |> coordinatesOfPoint mapInstance
            |> Result.map(fun r -> 
                {X = r.X + xOffset; Y = r.Y + yOffset}
            )
        | Between (_, point1, point2) ->
            let point1Coordinates = coordinatesOfPoint mapInstance point1
            let point2Coordinates = coordinatesOfPoint mapInstance point2
            match point1Coordinates, point2Coordinates with
            | Ok p1, Ok p2 -> Ok {X = (p1.X + p2.X) / 2; Y = (p1.Y + p2.Y) / 2}
            | Error e, _ -> Error e
            | _, Error e -> Error e


let shovelCoordinates = coordinatesOfPoint prunedMap "SHOVEL"
printfn "Shovel coordinates: %A" shovelCoordinates

let xCoordinates = coordinatesOfPoint map "X"
printfn "X coordinates: %A" xCoordinates

let resolvedPoints =
    map
    |> Map.keys
    |> Seq.map(fun locationName -> 
        locationName
        |> coordinatesOfPoint map
        |> Result.map(fun p -> locationName, p)
    )
    |> Array.ofSeq

let failed = resolvedPoints |> Array.filter Result.isOk |> Array.length
let succeeded = resolvedPoints |> Array.filter Result.isError |> Array.length

printfn "Failed %i vs succeeded %i" failed succeeded
let coordinatePointPairs = resolvedPoints |> Array.choose Result.toOption


// now find smallest x, smallest y, largest x, largest y
let smallestX = coordinatePointPairs |> Array.minBy (fun (_, p) -> p.X) |> snd |> _.X
let smallestY = coordinatePointPairs |> Array.minBy (fun (_, p) -> p.Y) |> snd |> _.Y
let largestX = coordinatePointPairs |> Array.maxBy(fun (_, p) -> p.X) |> snd |> _.X
let largestY = coordinatePointPairs  |> Array.maxBy(fun (_, p) -> p.Y) |> snd |> _.Y

let gridWidth = largestX - smallestX
let gridHeight = largestY - smallestY

printfn "Grid width: %i" gridWidth
printfn "Grid height: %i" gridHeight

let cols = 80
let rows = 60

let csv =
    coordinatePointPairs
    |> Array.map snd
    |> Array.map (fun p ->
        $"{p.X},{p.Y}"
    )

System.IO.File.WriteAllLines("output.csv", csv)

let nameOf instruction =
    match instruction with
    | At (name, _) -> name
    | Offset (name, _, _, _) -> name
    | Between (name, _, _) -> name

let duplicates =
    instructions
    |> Array.groupBy nameOf
    |> Array.filter (fun (_, defs) -> defs.Length > 1)

printfn "Names with multiple definitions: %i" duplicates.Length

duplicates
|> Array.truncate 10
|> Array.iter (fun (name, defs) ->
    printfn "%s:" name
    defs |> Array.iter (printfn "    %A"))