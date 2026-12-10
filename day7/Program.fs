open System.Collections.Generic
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

// SHOULD I START A NEW LOOP HERE??
let known = System.Collections.Generic.Dictionary<string, Position>()

let tryGet name =
    match known.TryGetValue name with
    | true, position -> Some position
    | false, _ -> None

let learn name position =
    known[name] <- position
    true

let tryLearn instruction =
    match instruction with
    | At (name, position) -> 
        match tryGet name with
        | None -> learn name position
        | Some _ -> false
    | Offset (name, xOffset, yOffset, fromPoint) ->
        match tryGet name, tryGet fromPoint with
        | None, Some fromPosition ->
            let newPosition = {X = fromPosition.X + xOffset; Y = fromPosition.Y + yOffset}
            learn name newPosition
        | Some namePosition, None -> 
            let newPosition = {X = namePosition.X - xOffset; Y = namePosition.Y - yOffset}
            learn fromPoint newPosition
        | _ -> false
    | Between (mid, point1, point2) ->
        match tryGet mid, tryGet point1, tryGet point2 with
        | None, Some p1, Some p2 ->
            let newPosition = {X = (p1.X + p2.X) / 2; Y = (p1.Y + p2.Y) / 2}
            learn mid newPosition
        | Some midPosition, None, Some p2 ->
            let newPosition = {X = 2 *midPosition.X - p2.X; Y = 2 * midPosition.Y - p2.Y}
            learn point1 newPosition
        | Some midPosition, Some p1, None ->
            let newPosition = {X = 2 * midPosition.X - p1.X; Y = 2 * midPosition.Y - p1.Y}
            learn point2 newPosition
        | _ -> false

let mutable changed = true
let mutable passes = 0

while changed do
    changed <- false
    passes <- passes + 1
    for instruction in instructions do
        if tryLearn instruction then
            changed <- true

printfn "Passes: %i, known positions: %i" passes known.Count
printfn "SHOVEL: %A" (tryGet "SHOVEL")
printfn "X: %A" (tryGet "X")

let csv =
    known
    |> List.ofSeq
    |> List.map (fun kp -> kp.Value)
    |> List.map (fun p ->
        $"{p.X},{p.Y}"
    )

let header = "X,Y"

System.IO.File.WriteAllLines("output.csv", header :: csv)


let namesIn instruction =
    match instruction with
    | At (name, _) -> [ name ]
    | Offset (name, _, _, fromPoint) -> [ name; fromPoint ]
    | Between (mid, point1, point2) -> [ mid; point1; point2 ]

// --- propagation, now reusable with any dictionary ---
let propagate (known: Dictionary<string, Position>) (instrs: Instruction array) =
    let tryGet name =
        match known.TryGetValue name with
        | true, position -> Some position
        | false, _ -> None

    let learn name position =
        known[name] <- position
        true

    let tryLearn instruction =
        match instruction with
        | At (name, position) ->
            match tryGet name with
            | None -> learn name position
            | Some _ -> false
        | Offset (name, dx, dy, fromPoint) ->
            match tryGet name, tryGet fromPoint with
            | None, Some f -> learn name { X = f.X + dx; Y = f.Y + dy }
            | Some n, None -> learn fromPoint { X = n.X - dx; Y = n.Y - dy }
            | _ -> false
        | Between (mid, point1, point2) ->
            match tryGet mid, tryGet point1, tryGet point2 with
            | None, Some a, Some b -> learn mid { X = (a.X + b.X) / 2; Y = (a.Y + b.Y) / 2 }
            | Some m, None, Some b -> learn point1 { X = 2 * m.X - b.X; Y = 2 * m.Y - b.Y }
            | Some m, Some a, None -> learn point2 { X = 2 * m.X - a.X; Y = 2 * m.Y - a.Y }
            | _ -> false

    let mutable changed = true
    while changed do
        changed <- false
        for instruction in instrs do
            if tryLearn instruction then changed <- true

// --- solve everything that's anchored ---
known.Clear()
propagate known instructions

// --- which instructions mention each name ---
let instructionsByName =
    instructions
    |> Array.collect (fun i -> namesIn i |> List.map (fun n -> n, i) |> Array.ofList)
    |> Array.groupBy fst
    |> Map.ofArray
    |> Map.map (fun _ pairs -> pairs |> Array.map snd)

// --- every name connected to start, ignoring direction ---
let componentOf start =
    let seen = HashSet<string>()
    let queue = Queue<string>()
    queue.Enqueue start
    while queue.Count > 0 do
        let name = queue.Dequeue()
        if seen.Add name then
            for instruction in instructionsByName[name] do
                for other in namesIn instruction do
                    if not (seen.Contains other) then queue.Enqueue other
    seen

let allNames = instructionsByName |> Map.keys |> Seq.length
let xGroup = componentOf "X"

let xGroupInstructions =
    instructions
    |> Array.filter (fun i -> xGroup.Contains (List.head (namesIn i)))

let anchors = xGroupInstructions |> Array.filter (function At _ -> true | _ -> false)
let alreadyKnown = xGroup |> Seq.filter known.ContainsKey |> Seq.length

printfn "All names: %i, known: %i" allNames known.Count
printfn "X group: %i names, %i instructions, %i At anchors, %i already known"
    xGroup.Count xGroupInstructions.Length anchors.Length alreadyKnown

// --- relative shape: pin TBC at 0,0 and propagate within the group ---
let relative = Dictionary<string, Position>()
relative["TBC"] <- { X = 0; Y = 0 }
propagate relative xGroupInstructions

printfn "Relative positions learned: %i of %i" relative.Count xGroup.Count
printfn "X relative to TBC: %A" (relative.GetValueOrDefault("X"))

let relativeCsv =
    relative.Values
    |> Seq.map (fun p -> $"{p.X},{p.Y}")
    |> List.ofSeq

System.IO.File.WriteAllLines("xgroup.csv", "X,Y" :: relativeCsv)

open System.Collections.Generic

let names =
    instructions
    |> Array.collect (namesIn >> Array.ofList)
    |> Array.distinct

let index = names |> Array.mapi (fun i name -> name, i) |> dict
let n = names.Length

// Solve one axis. Returns the determined values and whether the system was inconsistent.
let solveAxis (useX: bool) =
    let pick (p: Position) = if useX then p.X else p.Y
    let pickDelta dx dy = if useX then dx else dy

    // one row per instruction: coefficients for every name, plus the right-hand side at [n]
    let rows =
        instructions
        |> Array.map (fun instruction ->
            let row = Array.zeroCreate<float> (n + 1)
            let add name coefficient = row[index[name]] <- row[index[name]] + coefficient
            match instruction with
            | At (name, position) ->
                add name 1.0
                row[n] <- float (pick position)
            | Offset (name, dx, dy, fromPoint) ->
                add name 1.0
                add fromPoint -1.0
                row[n] <- float (pickDelta dx dy)
            | Between (mid, point1, point2) ->
                add mid 2.0
                add point1 -1.0
                add point2 -1.0
            row)

    // reduced row echelon form
    let pivotCols = ResizeArray<int>()
    let mutable r = 0
    for c in 0 .. n - 1 do
        if r < rows.Length then
            let mutable best = r
            for i in r + 1 .. rows.Length - 1 do
                if abs (rows[i][c]) > abs (rows[best][c]) then best <- i
            if abs (rows[best][c]) > 1e-9 then
                let tmp = rows[r]
                rows[r] <- rows[best]
                rows[best] <- tmp
                let pivot = rows[r][c]
                for k in 0 .. n do
                    rows[r][k] <- rows[r][k] / pivot
                for i in 0 .. rows.Length - 1 do
                    if i <> r then
                        let factor = rows[i][c]
                        if abs factor > 1e-12 then
                            for k in 0 .. n do
                                rows[i][k] <- rows[i][k] - factor * rows[r][k]
                pivotCols.Add c
                r <- r + 1

    // a value is determined only if its row has no free variables left in it
    let isPivot = HashSet<int>(pivotCols)
    let values = Dictionary<string, float>()
    pivotCols
    |> Seq.iteri (fun rowIndex c ->
        let row = rows[rowIndex]
        let determined =
            seq { 0 .. n - 1 }
            |> Seq.forall (fun k -> isPivot.Contains k || abs (row[k]) < 1e-9)
        if determined then values[names[c]] <- row[n])

    let inconsistent =
        rows
        |> Array.skip pivotCols.Count
        |> Array.exists (fun row -> abs (row[n]) > 1e-6)

    values, inconsistent

let xs, xInconsistent = solveAxis true
let ys, yInconsistent = solveAxis false

let solved = Dictionary<string, Position>()
for name in names do
    match xs.TryGetValue name, ys.TryGetValue name with
    | (true, x), (true, y) ->
        solved[name] <- { X = int (System.Math.Round x); Y = int (System.Math.Round y) }
    | _ -> ()

let nonInteger =
    names
    |> Array.filter (fun name ->
        match xs.TryGetValue name, ys.TryGetValue name with
        | (true, x), (true, y) -> abs (x - round x) > 1e-6 || abs (y - round y) > 1e-6
        | _ -> false)

printfn "Names: %i, solved: %i" n solved.Count
printfn "Inconsistent: X axis %b, Y axis %b" xInconsistent yInconsistent
printfn "Non-integer solutions: %i" nonInteger.Length
printfn "SHOVEL: %A" (solved.GetValueOrDefault "SHOVEL")
printfn "X: %A" (solved.GetValueOrDefault "X")

let solvedCsv =
    solved.Values
    |> Seq.map (fun p -> $"{p.X},{p.Y}")
    |> List.ofSeq

System.IO.File.WriteAllLines("output.csv", "X,Y" :: solvedCsv)