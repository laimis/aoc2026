// For more information see https://aka.ms/fsharp-console-apps

type Operation =
    | MultiplySeven
    | MultiplyEight
    | MultipleNine
    | Backspace
    | ZeroToOne
    | OneToNine
    | Oct
    | Eight
    | Nine
    | DividedByTwo

let exec number operation =
    match operation with
    | MultiplySeven -> number * 7
    | MultiplyEight -> number * 8
    | MultipleNine -> number * 9
    | Backspace -> number / 10
    | ZeroToOne -> number.ToString().Replace("0", "1") |> int
    | OneToNine -> number.ToString().Replace("1", "9") |> int
    | Oct -> System.Convert.ToString(number, 8) |> int
    | Eight -> $"{number}8" |> int
    | Nine -> $"{number}9" |> int
    | DividedByTwo -> number / 2


// [*7] [*8] [bksp] [0->1] [1->9] [oct] [8] [/2] [9]
let testOperations = [MultiplySeven; MultiplyEight; Backspace; ZeroToOne; OneToNine; Oct; Eight; Nine; DividedByTwo]

// [9] [*9] [/2] [1->9] [oct] [bksp]
let sampleOperations = [Nine; MultipleNine; DividedByTwo; OneToNine; Oct; Backspace]

let operations = testOperations

let nextLevel set =
    operations
    |> List.collect(fun op ->
        set
        |> List.ofSeq
        |> List.map(fun input -> exec input op)
        |> List.filter(fun result -> result <= 9999) // artificial limitation added by the  problemn statement
    )
    |> Set.ofList

let levelOne = nextLevel [0]

let levelTwo = nextLevel levelOne

let levelThree = nextLevel levelTwo

let result = Set.unionMany [levelOne; levelTwo; levelThree]

let sum = result |> Seq.sum

// what's in the result? output it so that I could debug it
printfn "%A" result

printfn "Sum: %i" sum

// now, do this in a loop and only stop if no new numbers are generated
let rec generateAllLevels currentSet =
    let nextSet = nextLevel currentSet
    if Set.isSubset nextSet currentSet then
        currentSet
    else
        generateAllLevels (Set.union currentSet nextSet)

let allLevels = generateAllLevels (Set.ofList [0])
printfn "Sum: %i" (allLevels |> Seq.sum)