#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllLines $"{__SOURCE_DIRECTORY__}\input.txt"
    |> List.ofSeq

let example =
    """A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

type Instruction =
    | At of name: string * x: int * y: int
    | Offset of name: string * dx: int * dy: int * from: string
    | Between of name: string * a: string * b: string

let parse (line: string) =
    let coords (s: string) =
        let parts = s.Split ','
        int parts[0], int parts[1]

    match line.Split ' ' with
    | [| name; "is"; "at"; xy |] ->
        let x, y = coords xy
        At(name, x, y)
    | [| name; "is"; dxy; "from"; from |] ->
        let dx, dy = coords dxy
        Offset(name, dx, dy, from)
    | [| name; "is"; "between"; a; "and"; b |] -> Between(name, a, b)
    | _ -> failwith $"Unparseable: {line}"

let nameOf =
    function
    | At(name, _, _)
    | Offset(name, _, _, _)
    | Between(name, _, _) -> name

let halfway (a: int) (b: int) = (a + b) / 2

let locate target instructions =
    let byName = instructions |> List.map (fun i -> nameOf i, i) |> Map.ofList
    let memo = System.Collections.Generic.Dictionary<string, int * int>()

    let rec loop stack =
        match stack with
        | [] -> memo[target]
        | name :: rest when memo.ContainsKey name -> loop rest
        | name :: rest ->
            let unresolved deps = deps |> List.filter (memo.ContainsKey >> not)

            match byName[name] with
            | At(_, x, y) ->
                memo[name] <- (x, y)
                loop rest
            | Offset(_, dx, dy, from) ->
                match unresolved [ from ] with
                | [] ->
                    let x, y = memo[from]
                    memo[name] <- (x + dx, y + dy)
                    loop rest
                | missing -> loop (missing @ stack)
            | Between(_, a, b) ->
                match unresolved [ a; b ] with
                | [] ->
                    let (ax, ay), (bx, by) = memo[a], memo[b]
                    memo[name] <- (halfway ax bx, halfway ay by)
                    loop rest
                | missing -> loop (missing @ stack)

    loop [ target ]
    
let solve input = input |> List.map parse |> locate "SHOVEL"

let run () =
    printf "Testing.."
    test <@ parse "A is at 10606,13707" = At("A", 10606, 13707) @>
    test <@ parse "B is +17,-161 from A" = Offset("B", 17, -161, "A") @>
    test <@ parse "G is +0,-0 from H" = Offset("G", 0, 0, "H") @>
    test <@ parse "SHOVEL is between F and C" = Between("SHOVEL", "F", "C") @>
    test <@ example |> List.map parse |> List.length = 8 @>
    test <@ example |> solve = (10185, 13797) @>
    printfn "...done!"

run ()

let (x,y) = solve input
printfn $"{x},{y}"