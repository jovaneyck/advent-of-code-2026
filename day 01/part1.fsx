#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllLines $@"{__SOURCE_DIRECTORY__}\input.txt"
    |> List.ofSeq

let example =
    """57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let solve (input : string seq) =
    input |> Seq.groupBy id |> Seq.sortByDescending (snd >> Seq.length) |> Seq.map fst |> Seq.take 3 |> Seq.map int |> Seq.reduce (*)

input |> solve

let run () =
    printf "Testing.."
    test <@ 1 + 1 = 2 @>
    test <@ solve example = 186276 @>
    printfn "...done!"

run ()
