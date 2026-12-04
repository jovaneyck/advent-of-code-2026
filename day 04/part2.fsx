#r "nuget: Unquote"
open Swensen.Unquote

let input =
    [ System.IO.File.ReadAllLines $"{__SOURCE_DIRECTORY__}\input.txt" |> String.concat "" ]

let example =
    """hehe""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

let solveSingle (barcode : char list) =
    seq {
        for p in 1 .. barcode.Length do
        let chunks =
            barcode
            |> List.chunkBySize p
            |> List.map (fun c -> c @ List.replicate (p - c.Length) '?')//pad the last bit with wildcard
        let columns = chunks |> List.transpose
        let isConsistent column = column |> List.filter ((<>) '?') |> List.distinct |> List.length <= 1
        if columns |> List.forall isConsistent then yield p
    } |> Seq.head
let solve barcodes = barcodes |> List.map (List.ofSeq >> solveSingle) |> List.sum

let run () =
    printf "Testing.."
    test <@ solveSingle (List.ofSeq "rgbrgbrgbr") = 3 @>
    test <@ solveSingle (List.ofSeq "?rv") = 2 @>
    test <@ solveSingle (List.ofSeq "o??v???y") = 5 @>
    test <@ solveSingle (List.ofSeq "??bg?v??") = 4 @>
    test <@ solveSingle (List.ofSeq "??b?????") = 1 @>
    test <@ solveSingle (List.ofSeq "???") = 1 @>
    
    test <@ solve [
        "rgbrgbrgbr"
        "?rv"
        "o??v???y"
        "??bg?v??"
        "??b?????"
        "???"
    ] = 16 @>

    test <@ solve [ "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r" ] = 16 @>
    printfn "...done!"

run ()

solve input