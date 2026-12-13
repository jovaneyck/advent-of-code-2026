#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllLines $"{__SOURCE_DIRECTORY__}\input.txt"
    |> List.ofSeq

let example =
    """Room "T":

92tt9
2929t
TTt2T
ttt29
99t9t

##.##
##..#
..#..
#...#
##.##


Room "t":

t9tt9
9t2tt
t9t9t
tt22t
9tt29

##.##
##..#
..#..
#..##
##.##


Room "9":

92229
ttt9t
t2ttt
t9t29
9tt9t

##.##
###.#
..#..
#.###
##.##


Room "2":

92299
222t2
222t2
9t222
29229

##.##
#..##
..#..
##..#
##.##""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

type Port = L | R | T | B
let ports = [ L; R; T; B ]

/// Shortest distances between a room's side-midpoint doors.
type RoomGraph = Map<Port * Port, int64>

type Room = { Recursive: string[]; Mundane: string[] }

let parse (lines: string list) =
    let rec go acc =
        function
        | [] -> Map.ofList acc
        | (header: string) :: rest ->
            let n = (List.head rest).Length
            let room = { Recursive = rest |> List.take n |> Array.ofList
                         Mundane = rest |> List.skip n |> List.take n |> Array.ofList }
            go ((header[6], room) :: acc) (List.skip (2 * n) rest)
    lines |> List.map (fun l -> l.Trim()) |> List.filter ((<>) "") |> go []

let door n port =
    let mid = n / 2
    match port with
    | L -> mid, 0
    | R -> mid, n - 1
    | T -> 0, mid
    | B -> n - 1, mid

/// The frontier is a Set ordered by (distance, node): a persistent priority queue with decrease-key via remove + add.
let dijkstra (neighbours: 'a -> ('a * int64) list) (start: 'a) : Map<'a, int64> =
    let relax d (frontier, dist) (next, w) =
        match Map.tryFind next dist with
        | Some old when old <= d + w -> frontier, dist
        | old ->
            let frontier = old |> Option.fold (fun f o -> Set.remove (o, next) f) frontier
            Set.add (d + w, next) frontier, Map.add next (d + w) dist
    let rec go (frontier: Set<int64 * 'a>) dist =
        if Set.isEmpty frontier then
            dist
        else
            let d, node as closest = Set.minElement frontier
            neighbours node |> List.fold (relax d) (Set.remove closest frontier, dist) ||> go
    go (Set.singleton (0L, start)) (Map.ofList [ start, 0L ])

let graphBetweenDoors neighbours (doorOf: Port -> 'a) : RoomGraph =
    [ for s in ports do
          let dist = dijkstra neighbours (doorOf s)
          for t in ports do
              match Map.tryFind (doorOf t) dist with
              | Some d when s <> t -> yield (s, t), d
              | _ -> () ]
    |> Map.ofList

let mundaneGraph (grid: string[]) =
    let n = grid.Length
    let isOpen (r, c) = r >= 0 && c >= 0 && r < n && c < n && grid[r][c] = '.'
    let neighbours (r, c) =
        [ r + 1, c; r - 1, c; r, c + 1; r, c - 1 ] |> List.filter isOpen |> List.map (fun p -> p, 1L)
    graphBetweenDoors neighbours (door n)

/// A recursively deployed room, treated as a grid of 4-door rooms that are only crossed through their midpoints.
let compositeGraph (graphs: Map<char, RoomGraph>) (template: string[]) =
    let n = template.Length
    let neighbours (r, c, p) =
        let inside =
            graphs[template[r][c]]
            |> Map.toList
            |> List.choose (fun ((a, b), w) -> if a = p then Some((r, c, b), w) else None)
        let across =
            match p with
            | R when c + 1 < n -> [ (r, c + 1, L), 1L ]
            | L when c > 0 -> [ (r, c - 1, R), 1L ]
            | B when r + 1 < n -> [ (r + 1, c, T), 1L ]
            | T when r > 0 -> [ (r - 1, c, B), 1L ]
            | _ -> []
        inside @ across
    graphBetweenDoors neighbours (fun p -> let r, c = door n p in r, c, p)

let levelUp (rooms: Map<char, Room>) graphs =
    rooms |> Map.map (fun _ room -> compositeGraph graphs room.Recursive)

let solve depth lines =
    let rooms = parse lines
    let mundane = rooms |> Map.map (fun _ room -> mundaneGraph room.Mundane)
    let graphs = [ 0..depth ] |> List.fold (fun g _ -> levelUp rooms g) mundane
    graphs['T'][(L, R)]

let run () =
    printf "Testing.."
    test <@ door 5 R = (2, 4) @>
    test <@ (parse example).Count = 4 @>
    let t = (parse example)['t']
    test <@ mundaneGraph t.Mundane =Map.ofList [ (R, T), 4L; (T, R), 4L; (L, B), 4L; (B, L), 4L ] @>
    test <@ solve 0 example = 40L @>
    test <@ solve 1 example = 222L @>
    test <@ solve 8 example = 19472200L @>
    test <@ solve 1 input = 39270L @>
    printfn "...done!"

run ()

solve 8 input |> printfn "%d"
