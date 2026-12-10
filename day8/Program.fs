let sampleInput = """Seed: abcde
Password start: 60
Password length: 8
"""

let realInput = """Seed: cdnbhrvq
Password start: 1290
Password length: 16"""

type Input = {
    Seed: string
    PasswordStart: int
    PasswordLength: int
}

let parseInput (input: string) : Input =
    let lines = input.Split([|'\r'; '\n'|], System.StringSplitOptions.RemoveEmptyEntries)
    let seed = lines[0].Replace("Seed: ", "")
    let passwordStart = lines[1].Replace("Password start: ", "") |> int
    let passwordLength = lines[2].Replace("Password length: ", "") |> int
    {
        Seed = seed
        PasswordStart = passwordStart
        PasswordLength = passwordLength
    }

let input = realInput |> parseInput

let rec generator (neededLength:int) (step:int) (currentString: string) =
    
    let substring = 
        currentString.Substring(step - 1, step).ToCharArray()
        |> Array.rev
        |> System.String

    let newString = currentString + substring

    // printfn "Step %i:" step
    // printfn "Taking %s" substring
    // printfn "Current %s" currentString
    // printfn $"{newString}"

    if newString.Length >= neededLength then
        newString
    else
        generator neededLength (step + 1) newString

let result = generator (input.PasswordStart + input.PasswordLength - 1) 1 input.Seed
let password = result.Substring(input.PasswordStart - 1, input.PasswordLength)
printfn "Password: %s" password


// Part 2
// figure out the algorithm just by trying to determine the
// first character
let rec charAtPosition (seed: string) (position: int64) =
    let seedLength = int64 seed.Length
    if position < seedLength then
        seed[int position]
    else
        // length of the string after step n
        let lengthOfTheStringAtStepN stepN = seedLength + stepN * (stepN + 1L) / 2L

        // estimate the step that wrote this position, then correct any float rounding
        let m = position - seedLength
        let estimate = int64 ((sqrt (8.0 * float m + 1.0) - 1.0) / 2.0) + 1L
        let rec fix n =
            if lengthOfTheStringAtStepN (n - 1L) > position then fix (n - 1L)
            elif lengthOfTheStringAtStepN n <= position then fix (n + 1L)
            else n
        let n = fix estimate

        // offset within step n's block, mirrored back into the source range
        let k = position - lengthOfTheStringAtStepN (n - 1L)
        charAtPosition seed (2L * n - 2L - k)

let offset = 100000000000000L
let firstCharIndex = offset + (input.PasswordStart |> int64) - 1L

printfn "The first position of interest is at %i" firstCharIndex

let charAtThatPosition = charAtPosition input.Seed firstCharIndex

printfn "Char at that position is %c" charAtThatPosition

let newPassword =
    [| for i in 0L .. int64 input.PasswordLength - 1L -> charAtPosition input.Seed (firstCharIndex + i) |]
    |> System.String

printfn "New password %s" newPassword