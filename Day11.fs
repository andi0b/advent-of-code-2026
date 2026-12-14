module aoc26.Day11

open FSharp.Text.RegexExtensions
open FSharp.Text.RegexProvider

[<Struct>]
type Range =
    {
        Start: int64
        Length: int64
    }

    member this.End = this.Start + this.Length - 1L

module Range =
    let inline fromScalar i = { Start = i; Length = 1L }

    let inline fromMinMax min max =
        if max < min then
            failwith "max must be >=min"

        { Start = min; Length = max - min + 1L }

    let inline tryJoin (a: Range) (b: Range) =
        if a.End + 1L >= b.Start then
            fromMinMax a.Start (max a.End b.End) |> Some
        else
            None

    let joinMany (ranges: Range seq) =
        let rec loop result remaining =
            match remaining with
            | cur :: next :: tail ->
                match tryJoin cur next with
                | Some joined -> loop result (joined :: tail)
                | None -> loop (cur :: result) (next :: tail)
            | _ -> remaining @ result

        let orderedList = ranges |> Seq.sortBy _.Start |> Seq.toList
        loop [] orderedList

    let tryFromMinMax min max =
        if max < min then
            None
        else
            Some { Start = min; Length = max - min + 1L }

    let withStartAt start (r: Range) = tryFromMinMax (max start r.Start) r.End

    let withEndAt en (r: Range) = tryFromMinMax r.Start (min en r.End)

type Pattern = Regex< @"= (?<fst>acc|-?\d+) (?<op>[+-]) (?<snd>acc|-?\d+)( if acc (?<cop>[<>]) (?<cnum>-?\d+))*" >

type Condition =
    | Unconditional
    | GreaterThan of int64
    | LowerThan of int64

type Operation =
    | Add of int64
    | Sub of int64

type Instruction = Operation * Condition

module Instruction =
    let parse str : Instruction =
        let m = Pattern().TypedMatch(str)

        match m.op.Value with
        | "+" -> Add m.snd.AsInt64
        | "-" -> Sub m.fst.AsInt64
        | _ -> failwith $"err in {str}"
        , match m.cop.TryValue with
          | Some ">" -> GreaterThan m.cnum.AsInt64
          | Some "<" -> LowerThan m.cnum.AsInt64
          | None -> Unconditional
          | _ -> failwith $"err in {str}"

    let apply acc instruction =
        let condition =
            match snd instruction with
            | Unconditional -> true
            | GreaterThan i -> acc > i
            | LowerThan i -> acc < i

        if condition then
            match fst instruction with
            | Add i -> acc + i
            | Sub i -> i - acc
        else
            acc

    let unapply (acc: Range) instruction =
        let passedThrough =
            match snd instruction with
            | Unconditional -> None
            | LowerThan c -> acc |> Range.withStartAt c
            | GreaterThan c -> acc |> Range.withEndAt c

        let transformed =
            match instruction with
            | _, Unconditional -> Some acc
            | Add x, LowerThan c -> acc |> Range.withEndAt (c + x - 1L)
            | Add x, GreaterThan c -> acc |> Range.withStartAt (c + x + 1L)
            | Sub x, LowerThan c -> acc |> Range.withStartAt (x - c + 1L)
            | Sub x, GreaterThan c -> acc |> Range.withEndAt (x - c - 1L)

        let transformedBack =
            transformed
            |> Option.map (fun a ->
                match fst instruction with
                | Add x -> { a with Start = a.Start - x }
                | Sub x -> { a with Start = x - a.End })

        [ passedThrough; transformedBack ] |> List.choose id

let part1 input =
    input |> Array.map Instruction.parse |> Array.fold Instruction.apply 2026L

let part2 input =
    let instructions = input |> Array.map Instruction.parse

    (instructions, [ Range.fromScalar 2026L ])
    ||> Array.foldBack (fun ins accs -> accs |> Seq.collect (fun acc -> Instruction.unapply acc ins) |> Range.joinMany)
    |> List.sumBy _.Length

let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example =
        [|
            "acc = acc + 48 if acc < 460"
            "acc = 1538 - acc"
            "acc = 2109 - acc if acc > 1055"
            "acc = acc + 513"
            "acc = acc + -8 if acc > 1554"
            "acc = 3937 - acc"
            "acc = 4773 - acc if acc > 2385"
            "acc = acc + 1 if acc > 2380"
            "acc = 4765 - acc if acc < 2382"
            "acc = acc + -1 if acc < 2384"
            "acc = 4769 - acc if acc < 2385"
            "acc = acc + -359"
        |]

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! 3545

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 40

    let r = Range.fromMinMax

    [<Fact>]
    let ``Range join many`` () =
        [ r 1 10; r 10 20; r 20 30; r 100 200; r 40 50; r 21 41 ] |> Range.joinMany
        =! [ r 100 200; r 1 50 ]

    [<Fact>]
    let ``Range start end at`` () =
        test <@ r 1 5 |> Range.withStartAt 1 = Some(r 1 5) @>
        test <@ r 1 5 |> Range.withStartAt 5 = Some(r 5 5) @>
        test <@ r 1 5 |> Range.withStartAt 10 = None @>
        test <@ r 1 5 |> Range.withStartAt 0 = Some(r 1 5) @>
        test <@ r 1 5 |> Range.withEndAt 3 = Some(r 1 3) @>
        test <@ r 1 5 |> Range.withEndAt 5 = Some(r 1 5) @>
        test <@ r 1 5 |> Range.withEndAt 10 = Some(r 1 5) @>
        test <@ r 1 5 |> Range.withEndAt 0 = None @>
