#r "nuget: Unquote"
open Swensen.Unquote
open System.Text.RegularExpressions

let input =
    System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}\input.txt"

let example = """[9] [*9] [/2] [1->9] [oct] [bksp]"""
let commands (s: string) =
    Regex.Matches(s, @"\[([^\]]+)\]") |> Seq.map _.Groups[1].Value |> List.ofSeq

type Command =
    | Append of string
    | Multiply of int
    | Divide of int
    | Replace of string * string
    | Oct
    | Backspace

let parse (command: string) =
    match command with
    | "oct" -> Oct
    | "bksp" -> Backspace
    | c when c.StartsWith '*' -> Multiply(int c[1..])
    | c when c.StartsWith '/' -> Divide(int c[1..])
    | c when c.Contains "->" ->
        let i = c.IndexOf "->"
        Replace(c[.. i - 1], c[i + 2 ..])
    | c -> Append c

let apply (value: int64) command =
    let digits = string value
    match command with
    | Append a -> int64 (digits + a)
    | Multiply a -> value * int64 a
    | Divide a -> value / int64 a
    | Replace(a, b) -> int64 (digits.Replace(a, b))
    | Oct -> int64 (System.Convert.ToString(value, 8))
    | Backspace -> value / 10L
    
let solve input =
    let applyAll start = List.fold apply start
    let combos = input |> commands |> List.map parse
    [ for i in combos do
          for j in combos do
              for k in combos do applyAll 0L [i;j;k]]
    |> List.distinct
    |> List.sum


let run () =
    printf "Testing.."
    test <@ commands example = [ "9"; "*9"; "/2"; "1->9"; "oct"; "bksp" ] @>
    test <@ commands example |> List.map parse = [ Append "9"; Multiply 9; Divide 2; Replace("1", "9"); Oct; Backspace ] @>
    let applyAll start = List.scan apply start >> List.tail
    test <@ applyAll 0L [ Append "3"; Append "3" ] = [ 3L; 33L ] @>
    test <@ applyAll 0L [ Multiply 11 ] = [ 0L ] @>
    test <@ applyAll 123L [ Multiply 11 ] = [ 1353L ] @>
    test <@ applyAll 118L [ Divide 7; Divide 7 ] = [ 16L; 2L ] @>
    test <@ applyAll 101L [ Replace("1", "8") ] = [ 808L ] @>
    test <@ applyAll 0L [ Replace("0", "8") ] = [ 8L ] @>
    test <@ applyAll 123L [ Oct; Oct ] = [ 173L; 255L ] @>
    test <@ applyAll 26L [ Backspace; Backspace; Backspace ] = [ 2L; 0L; 0L ] @>
    test <@ solve example = 4268L @>
    printfn "...done!"

run ()

solve input