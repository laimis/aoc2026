let fileInput = System.IO.File.ReadAllLines "input.txt"


let noDamageSample = "rgbrgbrgbr"
let noDamageSampleTwo = "rrrrrrrr"
let fullDamageSample = "?????????"
let partialDamanageSample = "o??v???y"


let worksInAllCases (input:string) = 

    [1..input.Length]
    |> Seq.find(fun L -> 
        
        let slotIndexes = 
            List.init L (fun slotIndex -> [slotIndex .. L .. input.Length - 1])

        let slotCharacters = 
            slotIndexes
            |> List.map (fun slot -> 
                slot |> List.map(fun indexValue -> input[indexValue]))

        let slotChecks =
            slotCharacters
            |> List.map (fun slot -> slot |> List.filter(fun c -> c <> '?') |> List.distinct |> List.length <= 1)

        // printfn "L=%d %A %A" L slotIndexes slotCharacters

        slotChecks |> List.forall id
            
        // false
    )

let input = fileInput

let outcomes = input |> Seq.map worksInAllCases

// total cost which is sum of instruction lengths
let totalCost = outcomes |> Seq.sum

printfn "Total cost: %d" totalCost

// now replace all new lines  in the input and run the cost calculation again
let noNewLines = String.concat ""input

let costWithoutNewLines = worksInAllCases noNewLines

printfn "Cost without new lines: %d" costWithoutNewLines