module aoc26.Day07

open System
open System.Collections.Generic
open System.IO
open FSharp.Text.RegexExtensions
open FSharp.Text.RegexProvider

type RAt = Regex< @"(?<id>[A-Z]+) is at (?<x>\d+),(?<y>\d+)" >
type RBetween = Regex< @"(?<id>[A-Z]+) is between (?<a>[A-Z]+) and (?<b>[A-Z]+)" >
type RRelative = Regex< @"(?<id>[A-Z]+) is (?<x>[+-][0-9]+),(?<y>[+-][0-9]+) from (?<ref>[A-Z]+)" >

[<Struct>]
type Point =
    {
        X: int
        Y: int
    }
    override x.ToString() = $"{x.X},{x.Y}"
    static member (+)(a, b) = { X = a.X + b.X; Y = a.Y + b.Y }
    static member (-)(a, b) = { X = a.X - b.X; Y = a.Y - b.Y }
    static member (/)(a, b) = { X = a.X / b; Y = a.Y / b }

let pt x y = { X = x; Y = y }

type Instruction =
    | At of string * Point
    | Between of string * string * string
    | Relative of string * Point * string

let parse input =
    seq {
        for m in RAt().TypedMatches(input) do
            yield At(m.id.Value, pt m.x.AsInt m.y.AsInt)

        for m in RBetween().TypedMatches(input) do
            yield Between(m.id.Value, m.a.Value, m.b.Value)

        for m in RRelative().TypedMatches(input) do
            yield Relative(m.id.Value, pt m.x.AsInt m.y.AsInt, m.ref.Value)
    }




let part1 (input: string) =
    let instructions = parse input |> Seq.toList
    let locations = Dictionary<string, Point>()

    let rec loop (list: Instruction list) =
        let mutable next = []

        for instruction in list do
            match instruction with
            | At(id, p) -> locations[id] <- p
            | Relative(id, vec, a) ->
                match locations.TryGetValue(a) with
                | true, pa -> locations[id] <- pa + vec
                | _ -> next <- Relative(id, vec, a) :: next
            | Between(id, a, b) ->
                match locations.TryGetValue(a), locations.TryGetValue(b) with
                | (true, pa), (true, pb) ->
                    let vec = pb - pa
                    locations[id] <- pa + vec / 2
                | _ -> next <- Between(id, a, b) :: next

        if next.Length = list.Length then () else loop next

    loop instructions

    locations |> Seq.map _.ToString() |>  String.concat "\n" |> fun t -> File.WriteAllText(@"day7_out.txt", t)

    locations["SHOVEL"].ToString()

let part2 (input: string) = 0

let run = runReadAllText part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example =
        "A is at 10606,13707\n\
         B is +17,-161 from A\n\
         C is -91,+60 from D\n\
         E is at 10379,13888\n\
         G is +0,-0 from H\n\
         SHOVEL is between F and C\n\
         F is at 9960,13817\n\
         D is between E and B"

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! "10185,13797"

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 0
