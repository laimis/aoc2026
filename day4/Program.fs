let fileInput = System.IO.File.ReadAllLines "input.txt"


let noDamageSample = "rgbrgbrgbr"
let noDamageSampleTwo = "rrrrrrrr"
let fullDamageSample = "?????????"
let partialDamanageSample = "o??v???y"


let worksInAllCases (input:string) = 
    // "o??v???y"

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


// let input = 
//     [
//         noDamageSample;
//         noDamageSampleTwo;
//         fullDamageSample;
//         partialDamanageSample
//     ]

let input = fileInput

let outcomes =
    input
    |> Seq.map(fun candidateBarCode ->
        
        let functionForSolution = worksInAllCases

        let shortedInstruction = functionForSolution candidateBarCode

        candidateBarCode, shortedInstruction
    )


outcomes |> Seq.iter (fun (barcode, instructionLength) -> printfn "%s -> %d" barcode instructionLength)

// total cost which is sum of instruction lengths
let totalCost = outcomes |> Seq.sumBy snd
printfn "Total cost: %d" totalCost