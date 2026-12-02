let waypointPattern = "roygbv"

// program can come from a file program.txt or user input, ask which
// to use

System.Console.WriteLine "Enter program OR press y for file..."
let userInput = System.Console.ReadLine()

let program =
    if userInput = "y" then
        System.IO.File.ReadAllText "program.txt"
    else
        userInput

let input = 
    Array.init program.Length (fun i -> waypointPattern)
    |> String.concat ""


// we travel through the input using the character positions defined in the program
let nextSegment (desiredWaypoint: char) (currentPosition: int) (input: string) =
    let index = input.IndexOf(desiredWaypoint, currentPosition)
    let segmentDistance = index - currentPosition
    segmentDistance

let distanceTravelledFunctional (programInput: string) =
    programInput.ToCharArray()
    |> Array.fold (fun (currentPosition, distanceTravelled) c ->
        let segmentDistance = nextSegment c currentPosition input
        currentPosition + segmentDistance + 1, distanceTravelled + segmentDistance + 1
    ) (input.IndexOf 'r' + 1, 0)

printfn "Distance traveled (functional): %d" (snd (distanceTravelledFunctional program))


// for part 2, traveling changes in order to maximize the distance traveled
// the idea is that the program changes on each step to choose the waypoint that maximizes the distance traveled
// you still start at red waypoint. After that, you should look at the program and get the next waypoint that maximizes the distance traveled.
// if you are at red, the next waypoint that maximizes the distance travelled is red again, if red is not available, then it's v, then b, then g, then y, then o.

// since we always start at red, we basically have to take the program, and re-arrange it so that it first has all the red waypoints, then all the v waypoints, 
// then all the b waypoints, and so on according to the maximizeDistanceOrder sequence and then we just feed it to the travel function like before it's just the program is rearranged

// ask user again if they want to provide the program for part 2 or use the program.txt file
System.Console.WriteLine "Enter program for part 2 OR press y for file..."
let userInputPart2 = System.Console.ReadLine()

let programPart2 =
    if userInputPart2 = "y" then
        System.IO.File.ReadAllText "program.txt"
    else
        userInputPart2

let maximizeDistanceOrder = "rvbgyo"
let rearrangedProgram =
    maximizeDistanceOrder
    |> Seq.map (fun c -> programPart2 |> Seq.filter ((=) c))
    |> Seq.concat
    |> Seq.map string
    |> String.concat ""

printfn "Distance traveled (functional, rearranged): %d" (snd (distanceTravelledFunctional rearrangedProgram))