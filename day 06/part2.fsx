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

let rec center (graph: Map<int, Set<int>>) =
    if graph.Count = 1 then
        graph |> Map.keys |> Seq.exactlyOne
    else
        let inner = graph |> Map.filter (fun _ neighbours -> neighbours.Count = 4)
        let innerLights = inner |> Map.keys |> Set.ofSeq
        inner |> Map.map (fun _ neighbours -> Set.intersect neighbours innerLights) |> center
let solve = List.map parse >> adjacency >> center

let run () =
    printf "Testing.."
    test <@ parse "7-8" = (7, [ 8 ]) @>
    test <@ parse "5-7,6,2" = (5, [ 7; 6; 2 ]) @>
    test <@ adjacency [ (1, [ 2 ]) ] = Map [ 1, set [ 2 ]; 2, set [ 1 ] ] @>
    test <@ adjacency [ (1, [ 2 ]); (2, [ 1 ]) ] = Map [ 1, set [ 2 ]; 2, set [ 1 ] ] @>
    test <@
        example |> List.map parse |> adjacency =
            Map [ 1, set [ 3; 4; 6 ]
                  2, set [ 5; 9 ]
                  3, set [ 1; 8 ]
                  4, set [ 1; 9 ]
                  5, set [ 2; 6; 7 ]
                  6, set [ 1; 5; 8; 9 ]
                  7, set [ 5; 8 ]
                  8, set [ 3; 6; 7 ]
                  9, set [ 2; 4; 6 ] ] @>
    test <@ center (Map [ 42, Set.empty ]) = 42 @>
    test <@ example |> solve = 6 @>
    printfn "...done!"

run ()

solve input