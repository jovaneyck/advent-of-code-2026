#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllLines $"{__SOURCE_DIRECTORY__}\input.txt"
    |> List.ofSeq

let toLines (s: string) =
    s.Split("\n") |> Array.map (fun s -> s.Trim()) |> List.ofSeq

let example =
    """...#..
......
F...F.
L..7..
......
...#..""" |> toLines

type Dir = N | E | S | W
type Tile = Set<Dir> // empty set = obstruction
type Grid = Map<int * int, Set<Tile>> // every tile a cell could still be

let directions = [ N; E; S; W ]
let opposite = function N -> S | S -> N | E -> W | W -> E
let step (x, y) = function N -> (x, y - 1) | S -> (x, y + 1) | E -> (x + 1, y) | W -> (x - 1, y)
let neighbours p = directions |> List.map (step p)

let shapes =
    [ '|', set [ N; S ]; '-', set [ E; W ]; 'F', set [ S; E ]
      '7', set [ S; W ]; 'L', set [ N; E ]; 'J', set [ N; W ] ]
    |> Map.ofList

let obstruction : Tile = Set.empty
let allShapes = shapes |> Map.values |> Set.ofSeq

let parse (lines: string list) : Grid =
    [ for y, line in List.indexed lines do
          for x, c in Seq.indexed line do
              let options =
                  match c with
                  | '#' -> set [ obstruction ]
                  | '.' -> allShapes
                  | c -> set [ shapes[c] ]
              (x, y), options ]
    |> Map.ofList

let optionsAt (grid: Grid) p =
    grid |> Map.tryFind p |> Option.defaultValue (set [ obstruction ])

let isTrace options = options <> set [ obstruction ]

let (|Resolved|_|) (options: Set<Tile>) =
    if options.Count = 1 then Some(Set.minElement options) else None

let resolvedTrace grid p =
    match optionsAt grid p with
    | Resolved tile when tile <> obstruction -> Some tile
    | _ -> None

let consistent grid p (tile: Tile) =
    directions
    |> List.forall (fun d ->
        optionsAt grid (step p d) |> Set.exists (fun n -> n.Contains(opposite d) = tile.Contains d))

// prunes inconsistent tiles from the cells in the worklist until nothing changes
let rec propagate grid changed worklist =
    match worklist with
    | [] -> Some(grid, changed)
    | p :: rest ->
        let options = optionsAt grid p
        let pruned = options |> Set.filter (consistent grid p)
        if pruned.IsEmpty then None
        elif pruned.Count = options.Count then propagate grid changed rest
        else propagate (Map.add p pruned grid) (Set.add p changed) (neighbours p @ rest)

// length of the chain of resolved traces through start, if it closes
let loopLength grid start (tile: Tile) =
    let rec follow p out length =
        let q = step p out
        if q = start then Some length
        else
            resolvedTrace grid q
            |> Option.bind (fun t -> follow q (t.Remove(opposite out) |> Set.minElement) (length + 1))
    follow start (Set.minElement tile) 1

// a closed loop that doesn't cover every trace can never become the single loop
let closesSubloop traceCount grid cells =
    cells
    |> Seq.exists (fun p ->
        resolvedTrace grid p
        |> Option.bind (loopLength grid p)
        |> Option.exists (fun length -> length < traceCount))

let mostConstrained (grid: Grid) =
    grid
    |> Map.toSeq
    |> Seq.filter (fun (_, options) -> options.Count > 1)
    |> Seq.sortBy (snd >> Set.count)
    |> Seq.tryHead

let completeLoop (grid: Grid) =
    let traceCount = grid |> Map.filter (fun _ -> isTrace) |> Map.count
    let rec search grid changed worklist =
        match propagate grid changed worklist with
        | None -> None
        | Some(grid, changed) when closesSubloop traceCount grid changed -> None
        | Some(grid, _) ->
            match mostConstrained grid with
            | None -> Some grid
            | Some(p, options) ->
                options
                |> Seq.tryPick (fun tile -> search (Map.add p (set [ tile ]) grid) (set [ p ]) (neighbours p))
    let cells = grid |> Map.keys |> List.ofSeq
    search grid (Set.ofList cells) cells

let baseTime =
    [ '|', 2; '-', 3; 'F', 5; '7', 7; 'L', 11; 'J', 13 ]
    |> List.map (fun (c, t) -> shapes[c], t)
    |> Map.ofList

let printTime (grid: Grid) =
    grid
    |> Map.toSeq
    |> Seq.sumBy (fun ((x, y), options) ->
        match options with
        | Resolved tile when tile <> obstruction -> int64 baseTime[tile] * int64 (1 + y + 1000 * x)
        | _ -> 0L)

let render (lines: string list) (grid: Grid) =
    let symbol = shapes |> Map.toSeq |> Seq.map (fun (c, t) -> t, c) |> Map.ofSeq
    lines
    |> List.mapi (fun y line ->
        line
        |> String.mapi (fun x _ ->
            match grid[x, y] with
            | Resolved tile when tile = obstruction -> '#'
            | Resolved tile -> symbol[tile]
            | _ -> '.'))

let repair lines = lines |> parse |> completeLoop |> Option.get

let solve lines = lines |> repair |> printTime

let run () =
    printf "Testing.."
    test <@ example |> repair |> render example = toLines """F-7#F7
L7|FJ|
FJLJFJ
L7F7L7
FJ|L7|
L-J#LJ""" @>
    test <@ solve example = 662985L @>
    let larger = toLines """..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
.........."""
    test <@ larger |> repair |> render larger = toLines """F7F-7F7F-7
|||FJ||L7|
||||FJL-J|
|LJLJF---J
L--7#L---7
F--JF-7F7|
|F7#L7||||
|||F7|LJLJ
|||||L---7
LJLJL----J""" @>
    test <@ solve larger = 2663193L @>
    printfn "...done!"

run ()

solve input |> printfn "%d"
