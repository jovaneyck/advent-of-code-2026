#r "nuget: Unquote"
open Swensen.Unquote

let input =
    System.IO.File.ReadAllLines $"{__SOURCE_DIRECTORY__}\input.txt"
    |> List.ofSeq

let example =
    """acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359""".Split("\n")
    |> Array.map (fun s -> s.Trim())
    |> List.ofSeq

type Operation =
    | Add of int64
    | SubtractFrom of int64

type Condition =
    | Always
    | LessThan of int64
    | GreaterThan of int64

type Instruction = Operation * Condition

let parseLine (line: string) : Instruction =
    let operation, condition =
        match line.Split(" if ") with
        | [| op; cond |] -> op, Some cond
        | _ -> line, None
    let operation =
        match operation.Split(' ') with
        | [| "acc"; "="; "acc"; "+"; x |] -> Add(int64 x)
        | [| "acc"; "="; x; "-"; "acc" |] -> SubtractFrom(int64 x)
        | _ -> failwith $"unknown operation: {operation}"
    let condition =
        match condition |> Option.map _.Split(' ') with
        | None -> Always
        | Some [| "acc"; "<"; y |] -> LessThan(int64 y)
        | Some [| "acc"; ">"; y |] -> GreaterThan(int64 y)
        | Some _ -> failwith $"unknown condition: {condition}"
    operation, condition

let parse = List.map parseLine

let holds acc =
    function
    | Always -> true
    | LessThan y -> acc < y
    | GreaterThan y -> acc > y

let apply acc =
    function
    | Add x -> acc + x
    | SubtractFrom x -> x - acc

let step acc ((operation, condition): Instruction) =
    if holds acc condition then apply acc operation else acc

let execute (program: Instruction list) (acc: int64) = List.fold step acc program

let solve lines = execute (parse lines) 2026L

let run () =
    printf "Testing.."
    test <@ parseLine "acc = acc + -3" = (Add -3L, Always) @>
    test <@ parseLine "acc = 93 - acc" = (SubtractFrom 93L, Always) @>
    test <@ parseLine "acc = acc + 10 if acc < 100" = (Add 10L, LessThan 100L) @>
    test <@ parseLine "acc = 2109 - acc if acc > 1055" = (SubtractFrom 2109L, GreaterThan 1055L) @>
    test <@ execute [ Add -3L, Always; SubtractFrom 93L, Always ] 11L = 85L @>
    test <@ execute [ Add 10L, LessThan 100L; Add 10L, LessThan 100L ] 90L = 100L @>
    test <@ execute [ Add 10L, GreaterThan 100L ] 100L = 100L @>
    test <@ solve example = 3545L @>
    printfn "...done!"

run ()

solve input |> printfn "%d"
