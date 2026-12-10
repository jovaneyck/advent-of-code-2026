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

let opposite = function N -> S | S -> N | E -> W | W -> E
let step (x, y) = function N -> (x, y - 1) | S -> (x, y + 1) | E -> (x + 1, y) | W -> (x - 1, y)

let shapes =
    [ '|', set [ N; S ]; '-', set [ E; W ]; 'F', set [ S; E ]
      '7', set [ S; W ]; 'L', set [ N; E ]; 'J', set [ N; W ] ]
    |> Map.ofList

let obstruction : Tile = Set.empty
let allShapes = shapes |> Map.values |> Set.ofSeq

let parse (lines: string list) : Map<int * int, Set<Tile>> =
    [ for y, line in List.indexed lines do
          for x, c in Seq.indexed line do
              let options =
                  match c with
                  | '#' -> set [ obstruction ]
                  | '.' -> allShapes
                  | c -> set [ shapes[c] ]
              (x, y), options ]
    |> Map.ofList

let prune (grid: Map<int * int, Set<Tile>>) =
    let at p = grid |> Map.tryFind p |> Option.defaultValue (set [ obstruction ])
    let consistent p (tile: Tile) =
        [ N; E; S; W ]
        |> List.forall (fun d ->
            at (step p d) |> Set.exists (fun n -> n.Contains(opposite d) = tile.Contains d))
    grid |> Map.map (fun p options -> options |> Set.filter (consistent p))

let rec fixpoint f x =
    let x' = f x
    if x' = x then x else fixpoint f x'

let baseTime =
    [ '|', 2; '-', 3; 'F', 5; '7', 7; 'L', 11; 'J', 13 ]
    |> List.map (fun (c, t) -> shapes[c], t)
    |> Map.ofList

let printTime grid =
    grid
    |> Map.toSeq
    |> Seq.sumBy (fun ((x, y), options: Set<Tile>) ->
        match Set.toList options with
        | [ tile ] when tile <> obstruction -> int64 baseTime[tile] * int64 (1 + y + 1000 * x)
        | _ -> 0L)

let render (lines: string list) grid =
    let symbol = shapes |> Map.toSeq |> Seq.map (fun (c, t) -> t, c) |> Map.ofSeq
    lines
    |> List.mapi (fun y line ->
        line
        |> String.mapi (fun x c ->
            match Set.toList (Map.find (x, y) grid) with
            | [ t ] when t <> obstruction -> symbol[t]
            | [ _ ] -> '#'
            | _ -> '.'))

let solve lines = lines |> parse |> fixpoint prune |> printTime

let run () =
    printf "Testing.."
    test <@ parse [ "#F." ] |> Map.find (0, 0) = set [ obstruction ] @>
    test <@ parse [ "#F." ] |> Map.find (1, 0) = set [ shapes['F'] ] @>
    test <@ parse [ "#F." ] |> Map.find (2, 0) = allShapes @>
    test <@ parse example |> prune |> Map.find (0, 0) = set [ shapes['F'] ] @>
    test <@ parse example |> fixpoint prune |> render example = toLines """F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ""" @>
    test <@ solve example = 290521L @>
    test <@ solve (toLines """F-7
|#|
L-J""") = 50104L @>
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
    test <@ larger |> parse |> fixpoint prune |> render larger = toLines """F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J""" @>
    test <@ solve larger = 1853455L @>
    printfn "...done!"

run ()

solve input