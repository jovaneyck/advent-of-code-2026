#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}\input.txt"
    
let parse (example : string) =
    example.Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let otherCorners (r, c) size =
    [ (r, c + size); (r + size, c); (r + size, c + size) ]

let solve (example : string list) =
    let trees =
        set [for ri in 0..(example.Length - 1) do
                 for ci in 0..(example[0].Length - 1) do
                     if example[ri][ci] = '#' then yield (ri,ci)]
    let maxSize = max example.Length example[0].Length
    [for topLeft in trees do
        for size in 1..maxSize do
            if otherCorners topLeft size |> List.forall trees.Contains then yield ()]
    |> List.length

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