module aoc26.Day03

open FSharp.HashCollections
open FSharp.Stats.Vector

let part1 (input: string array) =
    let treeAt row col =
        if row >= input.Length || col >= input[row].Length then
            false
        else
            input[row][col] = '#'

    let treesInRow row =
        input[row] |> Seq.indexed |> Seq.filter (fun x -> snd x = '#') |> Seq.map fst

    let isTreeRect a b row =
        if a >= b then
            failwith $"a must be smaller than b. row:{row} a:{a} b:{b}"

        let length = b - a
        let rowB = row + length
        treeAt rowB a && treeAt rowB b

    let findRectsInRow row =
        let trees = treesInRow row
        let combinations = Seq.allPairs trees trees |> Seq.filter (fun (a, b) -> a < b)

        seq {
            for a, b in combinations do
                if isTreeRect a b row then
                    (row, a, b)
        }

    let rects =
        [
            for row in 0 .. input.Length - 1 do
                yield! findRectsInRow row
        ]

    rects |> List.length

type Point = (struct (int32 * int32))

let part2 (input: string array) =
    let trees =
        seq {
            for row in 0 .. input.Length - 1 do
                for col in 0 .. input[row].Length - 1 do
                    if input[row][col] = '#' then
                        Point(col, row)
        }
        |> HashSet.ofSeq

    let isTopLeftSide (struct (x1, y1), struct (x2, y2)) = y1 >= y2 && x1 < x2

    let sides = Seq.allPairs trees trees |> Seq.filter isTopLeftSide

    let isRect (struct (x1, y1), struct (x2, y2)) =
        let tilt = y1 - y2
        let length = x2 - x1
        let p3, p4 = struct (x1 + tilt, y1 + length), struct (x2 + tilt, y2 + length)
        trees |> HashSet.contains p3 && trees |> HashSet.contains p4


    sides |> Seq.filter isRect |> Seq.length



let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example1 = [| "#.#.#"; "....."; "#.#.#"; "....."; "#.#.#" |]

    let example2 = [| "#####"; "#####"; "#####"; "#####"; "#####" |]

    [<Fact>]
    let ``Part 1 example`` () =
        part1 example1 =! 5
        part1 example2 =! 30

    [<Fact>]
    let ``Part 2 example`` () =
        [|
            "#.###" //
            ".##.#"
            "##.##"
            ".#.#."
            ".##.#"
        |]
        |> part2
        =! 5

        [|
            "#######"
            "#######"
            "#######"
            "#######"
            "#######"
            "#######"
            "#######"

        |]
        |> part2
        =! 196
