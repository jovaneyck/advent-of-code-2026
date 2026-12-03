#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}\input.txt"
    
let parse (example : string) =
    example.Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let solve (example : string list) =
    let trees =
        [for ri in 0..(example.Length - 1) do
             for ci in 0..(example[0].Length - 1) do
                 let cell = example[ri][ci]
                 if cell = '#' then yield (ri,ci)]
    [for (candidateRow, candidateCol) in trees do
        let candidateUperrights = trees |> List.filter (fun (r,c) -> r = candidateRow && c > candidateCol)
        let validUperrights =
            candidateUperrights |> List.filter (fun (curr, curc) ->
            let dimension = curc - candidateCol
            trees |> List.exists (fun (r,c) -> r = candidateRow + dimension && c = candidateCol)
            && trees |> List.exists (fun (r,c) -> r = candidateRow + dimension && c = candidateCol + dimension)
            )
        validUperrights |> List.length
    ] |> List.sum

let run () =
    printf "Testing.."
    test <@ 1 + 1 = 2 @>
    test <@ """#...#
                .....
                .....
                .....
                #...#"""
                |> parse
                |> solve = 1 @>
    test <@ """#.###
                .##.#
                ##.##
                .#.#.
                .##.#"""
                |> parse
                |> solve = 1 @>
    test <@ """#.#.#
                .....
                #.#.#
                .....
                #.#.#"""
                |> parse
                |> solve = 5 @>
    test <@ """#####
                #####
                #####
                #####
                #####"""
                |> parse
                |> solve = 30 @>
    printfn "...done!"

run ()

input |> parse |> solve