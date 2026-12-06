#r "nuget: Unquote"
open Swensen.Unquote

let input = System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}/input.txt"

let colors = "roygbv"

let lookup (src: char) (dest: char) =
    (colors.IndexOf dest - colors.IndexOf src + 5) % colors.Length + 1

let travel start instructions =
    Seq.append [ start ] instructions
    |> Seq.pairwise
    |> Seq.sumBy (fun (src, dest) -> lookup src dest)

let greedyOrder start instructions =
    (start, instructions)
    |> List.unfold (fun (location, remaining) ->
        match remaining with
        | [] -> None
        | _ ->
            let next = remaining |> List.maxBy (lookup location)
            let rest = remaining |> List.removeAt (remaining |> List.findIndex ((=) next))
            Some(next, (next, rest)))

let solve instructions =
    instructions |> List.ofSeq |> greedyOrder 'r' |> travel 'r'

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
