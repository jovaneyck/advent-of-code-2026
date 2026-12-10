#r "nuget: Unquote"
open Swensen.Unquote

let input = System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}\input.txt"

let example =
    """###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################"""

type Pos = int * int
type State = Pos list

type Region =
    { Open: Set<Pos>
      Robots: Pos list
      Shelters: Set<Pos> }

let parseRegion (block: string) : Region =
    let cells =
        [ for y, line in block.Split('\n') |> Seq.map _.Trim() |> Seq.indexed do
              for x, c in Seq.indexed line -> (x, y), c ]
    let positionsOf ch = cells |> List.filter (snd >> (=) ch) |> List.map fst
    { Open = cells |> List.filter (snd >> (<>) '#') |> List.map fst |> Set.ofList
      Robots = positionsOf '@'
      Shelters = positionsOf 'S' |> Set.ofList }

let parse (text: string) =
    text.Replace("\r", "").Split("\n\n") |> Array.map parseRegion |> List.ofArray

let directions = [ 1, 0; -1, 0; 0, 1; 0, -1 ]

let move (openCells: Set<Pos>) (x, y) (dx, dy) =
    let next = x + dx, y + dy
    if openCells.Contains next then next else (x, y)

let broadcast openCells (state: State) direction =
    state |> List.map (fun p -> move openCells p direction)

/// distance from start to every reachable node
let bfs (next: 'T -> 'T seq) (start: 'T) : Map<'T, int> =
    let rec loop frontier distance seen =
        if List.isEmpty frontier then seen
        else
            let seen = frontier |> List.fold (fun m node -> Map.add node distance m) seen
            let frontier = frontier |> Seq.collect next |> Seq.filter (seen.ContainsKey >> not) |> Seq.distinct |> List.ofSeq
            loop frontier (distance + 1) seen
    loop [ start ] 0 Map.empty

let unreachable = 1_000_000

/// exact number of broadcasts for two robots to both reach their shelters, from every pair of positions
let pairDistances (region: Region) (robotA: Pos) (robotB: Pos) : Pos * Pos -> int =
    let compartment robot = bfs (fun p -> directions |> Seq.map (move region.Open p)) robot |> Map.keys |> Array.ofSeq
    let cellsA, cellsB = compartment robotA, compartment robotB
    let indexOf (cells: Pos[]) = cells |> Array.mapi (fun i p -> p, i) |> Map.ofArray
    let indexA, indexB = indexOf cellsA, indexOf cellsB
    let moves (cells: Pos[]) index =
        Array.init (cells.Length * 4) (fun k -> Map.find (move region.Open cells[k / 4] (List.item (k % 4) directions)) index)
    let movesA, movesB = moves cellsA indexA, moves cellsB indexB
    let nb = cellsB.Length
    let size = cellsA.Length * nb
    let target state k = movesA[(state / nb) * 4 + k] * nb + movesB[(state % nb) * 4 + k]

    // reverse edges, grouped by target: predecessors of t are predecessors[offsets[t] .. offsets[t + 1] - 1]
    let offsets = Array.zeroCreate (size + 1)
    for s in 0 .. size - 1 do
        for k in 0..3 do
            let t = target s k
            offsets[t + 1] <- offsets[t + 1] + 1
    for t in 0 .. size - 1 do
        offsets[t + 1] <- offsets[t + 1] + offsets[t]
    let cursor = Array.copy offsets
    let predecessors = Array.zeroCreate (size * 4)
    for s in 0 .. size - 1 do
        for k in 0..3 do
            let t = target s k
            predecessors[cursor[t]] <- s
            cursor[t] <- cursor[t] + 1

    // backwards BFS from both robots in their shelter
    let shelterOf cells index =
        Map.find (cells |> Array.find region.Shelters.Contains) index
    let goal = shelterOf cellsA indexA * nb + shelterOf cellsB indexB
    let distance = Array.create size -1
    let queue = Array.zeroCreate size
    distance[goal] <- 0
    queue[0] <- goal
    let mutable head, tail = 0, 1
    while head < tail do
        let t = queue[head]
        head <- head + 1
        for e in offsets[t] .. offsets[t + 1] - 1 do
            let s = predecessors[e]
            if distance[s] < 0 then
                distance[s] <- distance[t] + 1
                queue[tail] <- s
                tail <- tail + 1

    fun (a, b) ->
        let d = distance[Map.find a indexA * nb + Map.find b indexB]
        if d < 0 then unreachable else d

/// lower bound: the hardest pair of robots
let pairwiseHeuristic (region: Region) : State -> int =
    let robots = region.Robots |> List.indexed
    let tables =
        [ for i, a in robots do
              for j, b in robots do
                  if i < j then i, j, pairDistances region a b ]
    fun state ->
        tables
        |> List.map (fun (i, j, table) -> table (state[i], state[j]))
        |> List.fold max 0

let aStar (start: 'T) (isGoal: 'T -> bool) (heuristic: 'T -> int) (next: 'T -> 'T seq) : int =
    let rec loop frontier best =
        let (_, cost, node) as top = Set.minElement frontier
        let frontier = Set.remove top frontier
        if isGoal node then cost
        elif cost > Map.find node best then loop frontier best
        else
            let improved =
                next node
                |> Seq.distinct
                |> Seq.filter (fun n -> cost + 1 < (best |> Map.tryFind n |> Option.defaultValue System.Int32.MaxValue))
                |> List.ofSeq
            loop
                (improved |> List.fold (fun f n -> Set.add (cost + 1 + heuristic n, cost + 1, n) f) frontier)
                (improved |> List.fold (fun b n -> Map.add n (cost + 1) b) best)
    loop (Set.singleton (heuristic start, 0, start)) (Map [ start, 0 ])

let fewestBroadcasts (region: Region) =
    aStar
        region.Robots
        (List.forall region.Shelters.Contains)
        (pairwiseHeuristic region)
        (fun state -> directions |> Seq.map (broadcast region.Open state))

let solve text =
    text |> parse |> List.map (fewestBroadcasts >> int64) |> List.reduce (*)

let run () =
    printf "Testing.."
    let openCells = set [ 0, 0; 1, 0 ]
    test <@ move openCells (0, 0) (1, 0) = (1, 0) @>
    test <@ move openCells (0, 0) (-1, 0) = (0, 0) @>
    test <@ broadcast openCells [ 0, 0; 1, 0 ] (1, 0) = [ 1, 0; 1, 0 ] @>
    test <@ bfs (fun n -> seq [ n + 1 ] |> Seq.filter ((>=) 3)) 0 = Map [ 0, 0; 1, 1; 2, 2; 3, 3 ] @>
    let tiny = parseRegion "#####\n#@.S#\n#####\n#@S##\n#####"
    let pairs = pairDistances tiny (1, 1) (1, 3)
    test <@ pairs ((1, 1), (1, 3)) = 2 @>
    test <@ pairs ((3, 1), (1, 3)) = 1 @>
    test <@ pairs ((3, 1), (2, 3)) = 0 @>
    test <@ aStar 0 ((=) 5) (fun _ -> 0) (fun n -> seq [ n + 1; n - 1 ]) = 5 @>
    test <@ parse example |> List.map fewestBroadcasts = [ 21; 16; 34 ] @>
    test <@ solve example = 11424L @>
    printfn "...done!"

run ()

#time
solve input |> printfn "%d" // 872606600
