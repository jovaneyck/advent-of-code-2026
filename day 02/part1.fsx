#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}\input.txt"

let example =
    """hehe""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let colors = "roygbv" |> Seq.indexed |> List.ofSeq
let dists =
    [for c1 in colors do
         for c2 in colors do
             if c1 = c2 then ((snd c1,snd c2), 6)
             else
                 let diff = fst c2 - fst c1
                 let dist = if diff < 0 then 6 + diff else diff
                 ((snd c1, snd c2), dist)]
    |> Map.ofList
let lookup src dest = dists |> Map.find (src, dest)

let runInstruction (pos, dist) instruction =
    (instruction, dist + lookup pos instruction)
let run instructions = instructions |> Seq.fold runInstruction ('r',0)
let solve instructions = run instructions |> snd

let runT () =
    printf "Testing.."
    test <@ lookup 'b' 'b' = 6 @>
    test <@ lookup 'g' 'v' = 2 @>
    test <@ lookup 'v' 'o' = 2 @>
    test <@ solve "roygbv" = 11 @>
    test <@ solve "vbgyor" = 30 @>
    test <@ solve "vvvvvv" = 35 @>
    printfn "...done!"

runT ()

input |> solve