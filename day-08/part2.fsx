#r "nuget: Unquote"
#r "nuget: FsCheck, 2.16.6"

open Swensen.Unquote
open FsCheck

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

// string length after N steps
let lengthAfter (seedLength : int64) (n : int64) = seedLength + n * (n + 1L) / 2L

// which step wrote position p
let stepOf (seedLength : int64) (p : int64) =
    let rec go n = if p < lengthAfter seedLength n then n else go (n + 1L)
    go 0L

// position p was copied from position origin
let origin (seedLength : int64) (p : int64) =
    let n = stepOf seedLength p
    let k = p - lengthAfter seedLength (n - 1L)
    2L * n - 2L - k

let password (seed : string) (start : int64) (length : int) =
    let seedLength = int64 seed.Length
    let rec charAt p = if p < seedLength then seed[int p] else charAt (origin seedLength p)
    [| start - 1L .. start - 2L + int64 length |] |> Array.map charAt |> System.String

(* tests *)

// brute force oracle from part 1
let step (s : string) N =
    let snippet = s.Substring(N - 1,N) |> Seq.rev |> Seq.map string |> String.concat ""
    String.concat "" [s; snippet]

// shrinks either component, keeping only valid candidates
let shrinkPair valid (a, b) =
    seq {
        for a' in Arb.shrink a -> a', b
        for b' in Arb.shrink b -> a, b'
    }
    |> Seq.filter valid

let seeds = Gen.elements [ 'a'..'z' ] |> Gen.nonEmptyListOf |> Gen.map (fun cs -> System.String(List.toArray cs)) |> Gen.filter (fun s -> s.Length >= 2)
let steps = Gen.choose (0, 30)

let seedLengths = Gen.choose (2, 20) |> Gen.map int64
let positions seedLength =
    Gen.oneof [
        Gen.choose (-2, 1) |> Gen.map (fun d -> seedLength + int64 d)
        Gen.choose (0, 100) |> Gen.map int64
        Gen.zip (Gen.choose (0, 1_000_000)) (Gen.choose (0, 99_999_999))
        |> Gen.map (fun (hi, lo) -> int64 hi * 100_000_000L + int64 lo) ]
let seedLengthsAndPositions =
    gen {
        let! seedLength = seedLengths
        let! p = positions seedLength
        return seedLength, p
    }

let distinctSeeds =
    gen {
        let! length = Gen.choose (2, 26)
        let! keys = Gen.arrayOfLength 26 (Gen.choose (0, 1000))
        return [| 'a'..'z' |] |> Array.zip keys |> Array.sortBy fst |> Array.take length |> Array.map snd |> System.String
    }

let ``length after N steps`` =
    let valid (seed : string, n) = seed.Length >= 2 && n >= 0
    Prop.forAll (Arb.fromGenShrink (Gen.zip seeds steps, shrinkPair valid)) (fun (seed, n) ->
        let actual = ([ 1..n ] |> List.fold step seed).Length |> int64
        let expected = lengthAfter seed.Length n
        actual = expected
        |@ $"seed={seed} n={n} actual={actual} expected={expected}")

let ``step N wrote position p`` =
    let valid (seedLength, p) = seedLength >= 2L && p >= 0L
    Prop.forAll (Arb.fromGenShrink (seedLengthsAndPositions, shrinkPair valid)) (fun (seedLength, p) ->
        let n = stepOf seedLength p
        ((n = 0L || lengthAfter seedLength (n - 1L) <= p) && p < lengthAfter seedLength n)
        |@ $"seedLength={seedLength} p={p} n={n}")

let ``position p holds the same char as its origin`` =
    let valid (seed : string, n) = seed.Length >= 2 && Seq.length (Seq.distinct seed) = seed.Length && n >= 0
    Prop.forAll (Arb.fromGenShrink (Gen.zip distinctSeeds steps, shrinkPair valid)) (fun (seed, n) ->
        let s = [ 1..n ] |> List.fold step seed
        let wrong =
            [ seed.Length .. s.Length - 1 ]
            |> List.filter (fun p -> s[p] <> s[int (origin seed.Length p)])
        List.isEmpty wrong
        |@ $"seed={seed} n={n} wrong positions={wrong}")

let ``origin always points backwards`` =
    let valid (seedLength, p) = seedLength >= 2L && p >= 0L
    Prop.forAll (Arb.fromGenShrink (seedLengthsAndPositions, shrinkPair valid)) (fun (seedLength, p) ->
        let o = if p < seedLength then 0L else origin seedLength p
        (p < seedLength || (0L <= o && o < p))
        |@ $"seedLength={seedLength} p={p} origin={o}")

let run () =
    printf "Testing.."
    test <@ parse example = ("abcde", 60, 8) @>
    test <@ step "abcde" 1 = "abcdea" @>
    test <@ step "abcdea" 2 = "abcdeacb" @>
    test <@ step "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccd" 11 = "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc" @>
    test <@ password "abcde" 60L 8 = "dceacbed" @>
    test <@ password "abcde" 100000000000060L 8 = "edebcaac" @>
    Check.QuickThrowOnFailure ``length after N steps``
    Check.QuickThrowOnFailure ``step N wrote position p``
    Check.QuickThrowOnFailure ``position p holds the same char as its origin``
    Check.QuickThrowOnFailure ``origin always points backwards``
    test <@ password seed start length = "mfbscpmknbskmfbs" @>
    printfn "...done!"

run ()

let (seed, start, length) = parse input
password seed (int64 start + 100000000000000L) length |> printfn "%s"