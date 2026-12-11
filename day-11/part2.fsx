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

/// None means unbounded in that direction
type Interval = { From: int64 option; To: int64 option }

let everything = { From = None; To = None }

let region =
    function
    | Always -> [ everything ]
    | LessThan y -> [ { From = None; To = Some(y - 1L) } ]
    | GreaterThan y -> [ { From = Some(y + 1L); To = None } ]

let outside =
    function
    | Always -> []
    | LessThan y -> [ { From = Some y; To = None } ]
    | GreaterThan y -> [ { From = None; To = Some y } ]

let intersect a b =
    let tighter pick x y =
        match x, y with
        | Some x, Some y -> Some(pick x y)
        | Some bound, None
        | None, Some bound -> Some bound
        | None, None -> None
    let i = { From = tighter max a.From b.From; To = tighter min a.To b.To }
    match i.From, i.To with
    | Some f, Some t when f > t -> None
    | _ -> Some i

let contains v i =
    (i.From |> Option.forall (fun f -> f <= v)) && (i.To |> Option.forall (fun t -> v <= t))

let transform i =
    function
    | Add x -> { From = i.From |> Option.map ((+) x); To = i.To |> Option.map ((+) x) }
    | SubtractFrom x -> { From = i.To |> Option.map ((-) x); To = i.From |> Option.map ((-) x) }

/// `Count` inputs map onto every value in `Range`
type Piece = { Range: Interval; Count: int64 }

/// sum overlapping pieces into a step function of disjoint pieces
let normalize (pieces: Piece list) =
    let edges =
        pieces
        |> List.collect (fun p ->
            (p.Range.From, p.Count) :: (p.Range.To |> Option.map (fun t -> Some(t + 1L), -p.Count) |> Option.toList))
        |> List.groupBy fst
        |> List.map (fun (at, deltas) -> at, List.sumBy snd deltas)
        |> List.sortBy fst // None (unbounded below) sorts first
    let starts = edges |> List.map fst
    let ends = (starts |> List.tail |> List.map (Option.map (fun next -> next - 1L))) @ [ None ]
    let counts = edges |> List.scan (fun total (_, delta) -> total + delta) 0L |> List.tail
    List.zip3 starts ends counts
    |> List.filter (fun (_, _, count) -> count <> 0L)
    |> List.map (fun (f, t, count) -> { Range = { From = f; To = t }; Count = count })

let step pieces ((operation, condition): Instruction) =
    [ for piece in pieces do
          for r in region condition do
              match intersect piece.Range r with
              | Some i -> { piece with Range = transform i operation }
              | None -> ()
          for r in outside condition do
              match intersect piece.Range r with
              | Some i -> { piece with Range = i }
              | None -> () ]
    |> normalize

let execute (program: Instruction list) =
    List.fold step [ { Range = everything; Count = 1L } ] program

let countAt v pieces =
    pieces |> List.filter (_.Range >> contains v) |> List.sumBy _.Count

let solve lines = execute (parse lines) |> countAt 2026L

let run () =
    printf "Testing.."
    let piece f t c = { Range = { From = f; To = t }; Count = c }
    test <@ intersect { From = None; To = Some 5L } { From = Some 3L; To = None } = Some { From = Some 3L; To = Some 5L } @>
    test <@ intersect { From = None; To = Some 2L } { From = Some 3L; To = None } = None @>
    test <@ intersect everything everything = Some everything @>
    test <@ transform { From = None; To = Some 5L } (SubtractFrom 10L) = { From = Some 5L; To = None } @>
    test <@ normalize [ piece (Some 0L) (Some 9L) 1L; piece (Some 5L) (Some 14L) 1L ]
                = [ piece (Some 0L) (Some 4L) 1L; piece (Some 5L) (Some 9L) 2L; piece (Some 10L) (Some 14L) 1L ] @>
    test <@ normalize [ piece (Some 0L) (Some 4L) 1L; piece (Some 10L) (Some 14L) 1L ]
                = [ piece (Some 0L) (Some 4L) 1L; piece (Some 10L) (Some 14L) 1L ] @>
    test <@ normalize [ piece None (Some 9L) 1L; piece (Some 5L) None 1L ]
                = [ piece None (Some 4L) 1L; piece (Some 5L) (Some 9L) 2L; piece (Some 10L) None 1L ] @>
    let shifted = execute [ Add 10L, LessThan 100L ]
    test <@ [ 50L; 105L; 115L ] |> List.map (fun v -> countAt v shifted) = [ 1L; 2L; 1L ] @>
    test <@ execute [ SubtractFrom 93L, Always ] |> countAt 85L = 1L @>
    test <@ solve example = 40L @>
    printfn "...done!"

run ()

solve input |> printfn "%d"
