module aoc26.Day11

open FSharp.Text.RegexExtensions
open FSharp.Text.RegexProvider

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

        match condition, fst instruction with
        | false, _ -> acc
        | true, Add i -> acc + i
        | true, Sub i -> i - acc

let part1 input =
    input |> Array.map Instruction.parse |> Array.fold Instruction.apply 2026L

let part2 (_: string array) = 0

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
    let ``Part 2 example`` () = part2 example =! 0
