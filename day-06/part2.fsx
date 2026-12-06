#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllLines $"{__SOURCE_DIRECTORY__}\input.txt"
    |> List.ofSeq

let example =
    """7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let parse (line: string) =
    let parts = line.Split '-'
    int parts[0], parts[1].Split ',' |> Array.map int |> List.ofArray

let adjacency lines =
    lines
    |> List.collect (fun (a, bs) -> bs |> List.collect (fun b -> [ a, b; b, a ]))
    |> List.groupBy fst
    |> List.map (fun (a, edges) -> a, edges |> List.map snd |> Set.ofList)
    |> Map.ofList

let layout (graph: Map<int, Set<int>>) =
    let isCorner light = graph[light].Count = 2
    let isBorder light = graph[light].Count < 4

    let rec walkEdge path =
        match path with
        | current :: _ :: _ when isCorner current -> List.rev path
        | current :: rest ->
            let next = graph[current] |> Seq.find (fun n -> isBorder n && Some n <> List.tryHead rest)
            walkEdge (next :: path)
        | [] -> []

    let nextRow previous current =
        let seen = Set.ofList (previous @ current)
        current |> List.choose (fun light -> Set.difference graph[light] seen |> Seq.tryExactlyOne)

    let firstRow = graph |> Map.findKey (fun light _ -> isCorner light) |> List.singleton |> walkEdge

    ([], firstRow)
    |> List.unfold (fun (previous, current) ->
        if current.IsEmpty then None else Some(current, (current, nextRow previous current)))
    |> List.mapi (fun y row -> row |> List.mapi (fun x light -> light, (x, y)))
    |> List.concat
    |> Map.ofList

let rotate (x, y) = -y, x
let flip (x, y) = -x, y

let orientations =
    [ id; rotate; rotate >> rotate; rotate >> rotate >> rotate ]
    |> List.collect (fun rotation -> [ rotation; rotation >> flip ])

let findPositionOf (layoutPositions: Map<int, int * int>) (target1, target2, target3) lightId =
    let f orientation lightId =
        let x, y = orientation layoutPositions[lightId]
        let x1, y1 = orientation layoutPositions[1]
        let targetX, targetY = target1
        x - x1 + targetX, y - y1 + targetY

    let orientation =
        orientations
        |> List.find (fun orientation -> f orientation 2 = target2 && f orientation 3 = target3)

    f orientation lightId

let run () =
    printf "Testing.."
    let graph = example |> List.map parse |> adjacency
    let positions = layout graph
    let shifted (x, y) = x + 10, y + 20
    test <@ positions |> Map.forall (fun light p -> findPositionOf positions (positions[1], positions[2], positions[3]) light = p) @>
    test <@
        positions
        |> Map.forall (fun light p ->
            findPositionOf positions (shifted positions[1], shifted positions[2], shifted positions[3]) light = shifted p) @>
    test <@ findPositionOf positions ((11, 20), (10, 22), (12, 20)) 7 = (12, 22) @>
    printfn "...done!"

run ()

let graph = input |> List.map parse |> adjacency
let (r,c) = findPositionOf (layout graph) ((47, 30), (29, 59), (56, 35)) 2026
let solution = $"{r},{c}"