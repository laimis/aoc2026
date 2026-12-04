// Advent of Code - Day 3

// harvest petrichor
// in the forst, the forest parts can be natural or artificial
// and the best petrichor comes in natural places
// artifial forests can be detected by looking at the spacing,
// they are somewhat evenly spaced

// the map is either a tree or ground. 
// trees are represented by '#' and ground by '.'

// count the number of times that four trees occur at the four courners
// of the square.

// find #, from there find the next # on the same row, note the distance
// can you find the # the same distance down and the same distance perpendicular
// if you can, you got the square you are looking for
// given a map, detect them all

let debugChar (c:char) = System.Console.Write c
let debugOutput (line:string) = System.Console.WriteLine line

let file = System.IO.File.ReadAllLines "input.txt"

type TreeOrGround =
    | Tree
    | Ground

type Point = { Y: int; X: int }
type Square =
    { TopLeft: Point
      TopRight: Point
      BottomRight: Point
      BottomLeft: Point }


let parseChar c = match c with | '#' -> Tree | '.' -> Ground | _ -> failwith "Invalid character"
let parseLine line = line |> Seq.map parseChar |> Seq.toArray

let convertRowToString (row:TreeOrGround array) =
    row
    |> Array.map(fun o -> match o with | Tree -> '#' | Ground -> '.')
    |> System.String

// let map = file |> Array.map parseLine
let sampleMap = """..#..
.....
#...#
.....
..#.."""

let map = sampleMap.Split("\r\n") |> Array.map parseLine


// now we have our map, let's go row by row and collect squares
let findSquaresInLine (rowIndex:int) (row:array<TreeOrGround>) =

    debugOutput $"Processing row {rowIndex}"

    row
    |> Array.mapi(fun columnIndex object  ->
        match object with
        | Tree -> 

            row[columnIndex+1..(row.Length - 1)]
            |> Array.mapi (fun candidateTreeIndexesI o ->
                match o with
                | Tree ->
                    
                    let distance = candidateTreeIndexesI + 1
                    
                    let notEnoughSpace = rowIndex + distance >= map.Length || columnIndex + distance >= row.Length
                    match notEnoughSpace with
                    | true -> 
                        None
                    | false ->

                        let sameRowDiffColumnChar = row[columnIndex + distance]
                        let diffRowSameColumnChar = map[rowIndex + distance][columnIndex]
                        let diffRowDiffColumnChar = map[rowIndex + distance][columnIndex + distance]

                        match sameRowDiffColumnChar, diffRowSameColumnChar, diffRowDiffColumnChar with
                        | Tree, Tree, Tree -> 
                            let square = {
                                TopLeft = {Y = rowIndex; X = columnIndex}; 
                                TopRight = {Y = rowIndex; X = columnIndex + distance}
                                BottomLeft = { Y = rowIndex + distance; X = columnIndex}
                                BottomRight = { Y = rowIndex + distance; X = columnIndex + distance}
                            }
                            Some square
                        | _ -> 
                            None
                | Ground -> None  
            )
            |> Array.choose id
        | Ground -> [||]
    )
    |> Array.concat

let foundSquares =
    map 
    |> Array.mapi (fun rowIndex row -> findSquaresInLine rowIndex row)
    |> Array.concat

debugOutput $"Found {foundSquares.Length} squares"

// 
// another approach is to first find all the trees in the map
let treePoints = 
    map
    |> Array.mapi (fun rowIndex row -> 
        row
        |> Array.mapi (fun columnIndex treeOrGround -> 
            match treeOrGround with
            | Tree -> 
                Some {Y = rowIndex; X = columnIndex}
            | Ground -> 
                None
        )
        |> Array.choose id
    )
    |> Array.concat


let allPairs =
    Array.allPairs treePoints treePoints
    |> Array.filter (fun (p1 , p2) -> p1 <> p2)

debugOutput $"Produced allPairs of length {allPairs.Length}"

// go over each 