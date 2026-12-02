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
    
//greedy instruction search
let greedy instructions location =
    let next = instructions |> List.distinct |> List.sortByDescending (lookup location) |> List.head
    let idx = instructions |> List.findIndex ((=) next)
    let rest = instructions |> List.removeAt idx
    (next, rest)

let rec run (location, distance) instructions =
    match instructions with
    | [] -> (location, distance)
    | _ ->
        let (nextI,restI) = greedy instructions location
        let (nextLoc, nextDist) = runInstruction (location, distance) nextI
        run (nextLoc, nextDist) restI
let solve instructions = run ('r', 0) (instructions |> Seq.toList) |> snd

let runT () =
    printf "Testing.."
    test <@ lookup 'b' 'b' = 6 @>
    test <@ lookup 'g' 'v' = 2 @>
    test <@ lookup 'v' 'o' = 2 @>
    test <@ solve "rybryb" = 32 @>
    test <@ solve "vrvbvg" = 33 @>
    test <@ solve "groovyyoyo" = 55 @>
    test <@ solve "roygbvroygbvroygbv" = 103 @>
    
    printfn "...done!"

runT ()

input |> solve