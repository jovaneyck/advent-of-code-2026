#r "nuget: Unquote"

open System.Linq
open Swensen.Unquote

let input =
    System.IO.File.ReadAllLines $"{__SOURCE_DIRECTORY__}\input.txt"
    |> List.ofSeq

let example =
    """Seed: abcde
Password start: 60
Password length: 8""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let parse (input : string list) =
    let seed = input[0].Substring(6)
    let start = input[1].Substring(16) |> int
    let length = input[2].Substring(17) |> int
    seed, start, length

let step (s : string) N =
    let snippet = s.Substring(N - 1,N) |> Seq.rev |> Seq.map string |> String.concat ""
    String.concat "" [s; snippet]

let rec solve (seed : string) (s: int) start length =
    if seed.Length >= (start - 1 + length) then
        seed.Substring(start - 1, length)
    else
        solve (step seed s) (s + 1) start length

let run () =
    printf "Testing.."
    test <@ parse example = ("abcde", 60, 8) @>
    test <@ step "abcde" 1 = "abcdea" @>
    test <@ step "abcdea" 2 = "abcdeacb" @>
    test <@ step "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccd" 11 = "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc" @>
    test <@ solve "abcde" 1 60 8 = "dceacbed" @>
    printfn "...done!"

run ()

let (seed, start, length) = parse input
solve seed 1 start length