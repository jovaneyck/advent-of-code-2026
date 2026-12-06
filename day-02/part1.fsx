#r "nuget: Unquote"
open Swensen.Unquote

let input = System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}/input.txt"

let colors = "roygbv"

let lookup (src: char) (dest: char) =
    (colors.IndexOf dest - colors.IndexOf src + 5) % colors.Length + 1

let solve instructions =
    Seq.append [ 'r' ] instructions
    |> Seq.pairwise
    |> Seq.sumBy (fun (src, dest) -> lookup src dest)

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
