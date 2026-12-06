module aoc26.Day06

open System.Collections.Generic
open FSharp.Text.RegexProvider

type Pattern = Regex< @"(?<from>\d+)-((?<tos>\d+),?)*" >

let parse input =
    let dict = Dictionary<int, int Set>()

    let parseLine l =
        let m = Pattern().TypedMatch(l)
        (m.from.Value |> int, m.tos.Captures |> Seq.map _.Value |> Seq.map int |> Set)

    let upsert from tos =
        match dict.TryGetValue from with
        | true, value -> dict[from] <- Set.union value tos
        | false, _ -> dict[from] <- tos

    for from, tos in input |> Seq.map parseLine do
        upsert from tos

        for to' in tos do
            upsert to' (Set.singleton from)

    dict

let part1 (input: string array) =
    let connections = parse input

    let corners =
        connections |> Seq.filter (fun kv -> kv.Value.Count = 2) |> Seq.map _.Key

    let grid = corners |> Seq.map (fun i -> KeyValuePair(i, 0)) |> Dictionary<int, int>

    let rec fill i =
        let origins =
            grid |> Seq.filter (fun x -> x.Value = i) |> Seq.map _.Key |> Seq.toList

        if origins.IsEmpty then
            ()
        else
            for o in origins do
                for target in connections[o] do
                    grid.TryAdd(target, i + 1) |> ignore

            fill (i + 1)

    fill 0

    grid |> Seq.maxBy _.Value |> _.Key

[<Struct>]
type Point =
    {
        X: int
        Y: int
    }

    static member (+)(a, b) = { X = a.X + b.X; Y = a.Y + b.Y }
    static member (-)(a, b) = { X = a.X - b.X; Y = a.Y - b.Y }

let pt x y = { X = x; Y = y }

let findLight input (fixedLights: (int * Point) list) id =
    let connections = parse input

    let distance a b =
        let hs = HashSet<int>([ a ])

        let rec visit i next =
            let next' =
                next |> Seq.collect (fun x -> connections[x]) |> Seq.filter hs.Add |> Seq.toList

            if next' |> List.contains b then
                (i + 1)
            else
                visit (i + 1) next'

        visit 0 [ a ]

    let manhattanDiamond size =
        seq {
            for i in (-size) .. (size) do
                yield pt (size - (abs i)) i

                if (abs i) <> size then
                    yield pt (-(size - (abs i))) i
        }

    let fixedLightDiamonds =
        seq {
            for li, lp in fixedLights do
                let dist = distance li id
                manhattanDiamond dist |> Seq.map (fun p -> p + lp) |> Set
        }

    Set.intersectMany fixedLightDiamonds
    |> Seq.map (fun p -> $"{p.X},{p.Y}")
    |> String.concat ";"

let part2 input =
    findLight input [ (1, pt 47 30); (2, pt 29 59); (3, pt 56 35) ] 2026

let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example = [| "7-8"; "6-9,8"; "1-4,6"; "5-7,6,2"; "9-2,4"; "3-1"; "8-3" |]

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! 6

    [<Fact>]
    let ``Part 2 example`` () =
        findLight example [ (1, pt 11 20); (2, pt 10 22); (3, pt 12 20) ] 7 =! "12,22"
