
type Light = {
    ID: string
    Connections: System.Collections.Generic.List<Light>
}

let file = System.IO.File.ReadAllLines("input.txt")

// 204-1268,1404,1093,579
// 624-1531,841
// 339-1460,1123
// 20-974
// 541-507,784
// 713-945
// 1609-1176,312,950

let sample = """7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"""

let sampleInput = sample.Split(System.Environment.NewLine)

let tree = System.Collections.Generic.Dictionary<string, Light>()

let addToConnectionsIfNeeded (node1:Light) (node2:Light) =
    
    let innerAdd n1 n2 =
        match n1.Connections.FindIndex(fun n -> n.ID = n2.ID) with
        | -1 -> n1.Connections.Add n2
        | _ -> ()

    innerAdd node1 node2
    innerAdd node2 node1

let createNodeInTreeIfNeeded nodeId =
    match tree.TryGetValue nodeId with
    | true, node -> node
    | false, _ ->
        let node = {ID = nodeId; Connections = new System.Collections.Generic.List<Light>()}
        tree.Add(node.ID, node)
        node

type LightWithDistance = {Light: Light; Distance: int}
let findDistance currentNode searchId =
    
    let visited = new System.Collections.Generic.HashSet<string>()
    
    let queue = new System.Collections.Generic.Queue<LightWithDistance>()

    let enqueueUnvisited n distance =
        match visited.Contains n.ID with
        | true -> ()
        | false -> 
            visited.Add n.ID |> ignore
            queue.Enqueue {Light=n;Distance=distance}

    let mutable found = None

    enqueueUnvisited currentNode 0

    while found.IsNone && queue.Count > 0 do
        let nodeWithDistance = queue.Dequeue()

        match nodeWithDistance.Light.ID = searchId with
        | true -> found <- Some nodeWithDistance
        | false -> 
            nodeWithDistance.Light.Connections
            |> Seq.iter(fun c -> enqueueUnvisited c (nodeWithDistance.Distance + 1))

    match found with
    | None -> None
    | Some node -> Some (node.Light, node.Distance)

let processLine (line:string) =

    match line.Split "-" with
    | [|nodeId; connectionPart|] ->
        let connections = connectionPart.Split ","
        let light = createNodeInTreeIfNeeded nodeId

        connections
        |> Array.iter(fun c ->
            let node = createNodeInTreeIfNeeded c
            addToConnectionsIfNeeded light node
        )
    | _ -> failwithf "Unexpected line format %s" line

let input = file

input |> Array.iter processLine

printfn "Now we have %i nodes" tree.Count

// find corners
let corners =
    tree.Values
    |> Seq.filter(fun n -> n.Connections.Count = 2)
    |> List.ofSeq

match corners.Length with
| 4 -> () // all good
| n -> failwithf "Found %i corners instead of 4" n

printfn "Found corners: %A" (corners |> List.map(fun c -> c.ID))

// go over all nodes in the tree and find a node where a distance to four corners is equal, 
// that's our winner

let middle =
    tree.Values
    |> Seq.find (fun candidate -> 
        let distances =
            corners
            |> List.map(fun corner -> findDistance corner candidate.ID |> Option.get)
            |> List.map snd

        distances |> List.distinct |> List.length = 1
    )

printfn "Middle %s" middle.ID


