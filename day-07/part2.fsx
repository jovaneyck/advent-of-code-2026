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

// Every instruction is a linear equation over the unknown locations, solved for x and y
//   At:      n            = c
//   Offset:  n - from     = d
//   Between: 2n - a - b   = 0 (from n = (a+b) / 2)
// A location is determined iff in the fully reduced system its row mentions no other free location.
type Equation =
    { Coefficients: Map<string, bigint>
      Constant: bigint * bigint }

let equationOf instruction =
    let terms, (cx, cy) =
        match instruction with
        | At(name, x, y) -> [ name, 1I ], (x, y)
        | Offset(name, dx, dy, from) -> [ name, 1I; from, -1I ], (dx, dy)
        | Between(name, a, b) -> [ name, 2I; a, -1I; b, -1I ], (0, 0)

    { Coefficients =
        terms
        |> List.groupBy fst
        |> List.map (fun (n, cs) -> n, List.sumBy snd cs)
        |> List.filter (fun (_, c) -> c <> 0I)
        |> Map.ofList
      Constant = bigint cx, bigint cy }

// Divide the whole equation (coefficients and constants) by their common factor.
let normalize e =
    let cx, cy = e.Constant

    let g =
        (Map.values e.Coefficients |> List.ofSeq) @ [ cx; cy ]
        |> List.fold (fun g c -> bigint.GreatestCommonDivisor(g, c)) 0I

    if g <= 1I then
        e
    else
        { Coefficients = e.Coefficients |> Map.map (fun _ c -> c / g)
          Constant = cx / g, cy / g }

// Gaussian elimination:
//   1. swap two equations      -> implicit (we use a map)
//   2. scale by a non-zero k   -> scale (and normalize)
//   3. add one to another      -> add
let scale k e =
    let cx, cy = e.Constant

    { Coefficients = e.Coefficients |> Map.map (fun _ c -> k * c)
      Constant = k * cx, k * cy }

// Term-by-term sum (constants included). Terms that cancel to 0 are dropped.
let add e1 e2 =
    let (x1, y1), (x2, y2) = e1.Constant, e2.Constant

    { Coefficients =
        e2.Coefficients
        |> Map.fold
            (fun sum n c ->
                let total = (sum |> Map.tryFind n |> Option.defaultValue 0I) + c
                if total = 0I then Map.remove n sum else Map.add n total sum)
            e1.Coefficients
      Constant = x1 + x2, y1 + y2 }

// Scale both so the location's terms are equal and opposite, then add: the location cancels out.
let eliminate name pivot e =
    match e.Coefficients.TryFind name with
    | None -> e
    | Some c -> add (scale pivot.Coefficients[name] e) (scale -c pivot) |> normalize

// Gauss-Jordan
let reduce equations =
    equations
    |> List.fold
        (fun (pivots: Map<string, Equation>) e ->
            let e = pivots |> Map.fold (fun e name pivot -> eliminate name pivot e) e

            match Seq.tryHead e.Coefficients with
            | None -> pivots
            | Some kv -> pivots |> Map.map (fun _ -> eliminate kv.Key e) |> Map.add kv.Key e)
        Map.empty

let locate target instructions =
    let pivots = instructions |> List.map equationOf |> reduce
    let e = pivots[target] 
    let c = e.Coefficients[target]
    let cx, cy = e.Constant

    int (cx / c), int (cy / c)

let run () =
    printf "Testing.."
    test <@ parse "A is at 10606,13707" = At("A", 10606, 13707) @>
    test <@ parse "B is +17,-161 from A" = Offset("B", 17, -161, "A") @>
    test <@ parse "G is +0,-0 from H" = Offset("G", 0, 0, "H") @>
    test <@ parse "SHOVEL is between F and C" = Between("SHOVEL", "F", "C") @>
    test <@ example |> solve = (10185, 13797) @>
    
    test <@ [ At("A", 5, 5); Offset("A", 1, 2, "B") ] |> locate "B" = (4, 3) @>
    test <@ [ At("M", 4, 4); At("A", 0, 0); Between("M", "A", "B") ] |> locate "B" = (8, 8) @>
    test <@ [ At("M", 4, 4); At("B", 0, 0); Between("M", "A", "B") ] |> locate "A" = (8, 8) @>
    test <@ Offset("A", 1, 2, "A") |> equationOf = { Coefficients = Map.empty; Constant = (1I, 2I) } @>
    test <@ Between("M", "A", "A") |> equationOf = { Coefficients = Map [ "A", -2I; "M", 2I ]; Constant = (0I, 0I) } @>
    test <@ [ Offset("K", 1, 1, "B"); Offset("K", 1, 1, "H"); At("B", 3, 3) ] |> locate "H" = (3, 3) @>
    raises<exn> <@ [ Between("M", "A", "B"); At("A", 0, 0) ] |> locate "M" @>
    test <@ [ At("CD", 1, 2); Between("CD", "F", "P"); Between("X", "P", "F") ] |> locate "X" = (1, 2) @>
    test <@ { Coefficients = Map [ "A", 1I; "B", -2I ]; Constant = (3I, 0I) } |> scale -2I = { Coefficients = Map [ "A", -2I; "B", 4I ]; Constant = (-6I, 0I) } @>
    test <@
        add { Coefficients = Map [ "A", 1I; "B", -2I ]; Constant = (3I, 1I) } { Coefficients = Map [ "B", 2I; "C", 1I ]; Constant = (1I, 1I) }
            = { Coefficients = Map [ "A", 1I; "C", 1I ]; Constant = (4I, 2I) } @>
    printfn "...done!"

run ()

let (x,y) = input |> List.map parse |> locate "X"
printfn $"{x},{y}"