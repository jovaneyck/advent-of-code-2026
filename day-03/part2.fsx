#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}\input.txt"
    
let parse (example : string) =
    example.Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let otherCorners (r, c) (dr, dc) =
    let (pr, pc) = (dc, -dr) // edge rotated by 90deg
    [ (r + dr, c + dc); (r + pr, c + pc); (r + dr + pr, c + dc + pc) ]

let solve (example : string list) =
    let trees =
        set [for ri in 0..(example.Length - 1) do
                 for ci in 0..(example[0].Length - 1) do
                     if example[ri][ci] = '#' then yield (ri,ci)]
    let maxSize = max example.Length example[0].Length
    let edges = [for dr in 0..maxSize do for dc in 1..maxSize -> (dr, dc)]
    [for corner in trees do
        for edge in edges do
            if otherCorners corner edge |> List.forall trees.Contains then yield ()]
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
    test <@ """.#...
                ....#
                .....
                #....
                ...#."""
                |> parse
                |> solve = 1 @>
    test <@ """..#..
                .....
                #...#
                .....
                ..#.."""
                |> parse
                |> solve = 1 @>
    test <@ """....#..
                .......
                #......
                .......
                ......#
                .......
                ..#...."""
                |> parse
                |> solve = 1 @>
    test <@ """#..#..#
                .......
                .......
                #..#..#
                .......
                .......
                #..#..#"""
                |> parse
                |> solve = 6 @>
    test <@ """..#....
                ....#..
                .#....#
                ...#...
                #....#.
                ..#....
                ....#.."""
                |> parse
                |> solve = 6 @>
    test <@ """#.###
                .##.#
                ##.##
                .#.#.
                .##.#"""
                |> parse
                |> solve = 5 @>
    test <@ """#######
                #######
                #######
                #######
                #######
                #######
                #######"""
                |> parse
                |> solve = 196 @>
    printfn "...done!"

run ()

input |> parse |> solve