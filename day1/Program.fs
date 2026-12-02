
// input is a list of numbers, one per line
let input = 
    System.IO.File.ReadAllLines("input.txt")
    |> Array.map int


// need to find three most frequent numbers, 
// we could use a frequency map and then sort by frequency

let frequency = 
    input
    |> Array.countBy id

let sorted = frequency |> Array.sortByDescending snd

let top3 = sorted |> Array.truncate 3 |> Array.map fst
let bottom3 = sorted |> Array.rev |> Array.truncate 3 |> Array.map fst

let reducer number acc = number * acc

let reducer2 = (*)

let top3Product = top3 |> Array.reduce reducer
let bottom3Product = bottom3 |> Array.reduce reducer


System.Console.WriteLine $"Top: {top3Product}. Bottom: {bottom3Product}"

let frequencyMap = 
    input
    |> Array.fold (fun acc num ->
        let count = defaultArg (Map.tryFind num acc) 0
        Map.add num (count + 1) acc
    ) Map.empty

let topThree = 
    frequencyMap
    |> Map.toList
    |> List.sortByDescending snd
    |> List.truncate 3

// printfn "Top three most frequent numbers: %A" topThree

// multiple them
let productOfTopThree = 
    topThree
    |> List.map fst
    |> List.reduce (*)

printfn "Product of top three most frequent numbers: %d" productOfTopThree

// now let's find the three least frequent numbers

let bottomThree = 
    frequencyMap
    |> Map.toList
    |> List.sortBy snd
    |> List.truncate 3

// printfn "Bottom three least frequent numbers: %A" bottomThree

let productOfBottomThree = 
    bottomThree
    |> List.map fst
    |> List.reduce (*)

printfn "Product of bottom three least frequent numbers: %d" productOfBottomThree

