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