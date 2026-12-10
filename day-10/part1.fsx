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

type Region =
    { Open: Set<Pos>
      Robots: Pos list
      Shelters: Pos list }

let parseRegion (block: string) : Region =
    let cells =
        [ for y, line in block.Split('\n') |> Seq.map _.Trim() |> Seq.indexed do
              for x, c in Seq.indexed line -> (x, y), c ]
    let positionsOf ch = cells |> List.filter (snd >> (=) ch) |> List.map fst
    { Open = cells |> List.filter (snd >> (<>) '#') |> List.map fst |> Set.ofList
      Robots = positionsOf '@'
      Shelters = positionsOf 'S' }

let parse (text: string) =
    text.Replace("\r", "").Split("\n\n") |> Array.map parseRegion |> List.ofArray

let neighbours (x, y) = [ x + 1, y; x - 1, y; x, y + 1; x, y - 1 ]

let distancesFrom (openCells: Set<Pos>) (start: Pos) : Map<Pos, int> =
    let rec bfs frontier distance seen =
        if Set.isEmpty frontier then seen
        else
            let seen = frontier |> Set.fold (fun m p -> Map.add p distance m) seen
            let next =
                frontier
                |> Seq.collect neighbours
                |> Seq.filter (fun p -> openCells.Contains p && not (seen.ContainsKey p))
                |> Set.ofSeq
            bfs next (distance + 1) seen
    bfs (Set.singleton start) 0 Map.empty

let unreachable = 1_000_000

/// cheapest cost found so far for each set of taken shelters
type Cheapest = Map<Set<Pos>, int>

let placeRobot (shelters: Pos list) (cheapest: Cheapest) (distances: Map<Pos, int>) : Cheapest =
    [ for KeyValue(taken, cost) in cheapest do
          for shelter in shelters do
              if not (taken.Contains shelter) then
                  let distance = distances |> Map.tryFind shelter |> Option.defaultValue unreachable
                  taken.Add shelter, cost + distance ]
    |> List.groupBy fst
    |> List.map (fun (taken, options) -> taken, options |> List.map snd |> List.min)
    |> Map.ofList

let fewestInstructions (region: Region) =
    region.Robots
    |> List.map (distancesFrom region.Open)
    |> List.fold (placeRobot region.Shelters) (Map [ Set.empty, 0 ])
    |> Map.values
    |> Seq.min

let solve text =
    text |> parse |> List.map (fewestInstructions >> int64) |> List.reduce (*)

let run () =
    printf "Testing.."
    let regions = parse example
    test <@ regions |> List.map (_.Robots >> List.length) = [ 3; 4; 3 ] @>
    test <@ distancesFrom (set [ 0, 0; 1, 0; 1, 1 ]) (0, 0) = Map [ (0, 0), 0; (1, 0), 1; (1, 1), 2 ] @>
    test <@ distancesFrom (set [ 0, 0; 2, 0 ]) (0, 0) |> Map.containsKey (2, 0) |> not @>
    test <@ regions |> List.map fewestInstructions = [ 28; 36; 48 ] @>
    test <@ solve example = 48384L @>
    printfn "...done!"

run ()

solve input |> printfn "%d"
