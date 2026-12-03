module aoc26.Day03

let part1 (input: string array) =
    let treeAt row col =
        if row >= input.Length || col >= input[row].Length then
            false
        else
            input[row][col] = '#'

    let treesInRow row =
        input[row] |> Seq.indexed |> Seq.filter (fun x -> snd x = '#') |> Seq.map fst

    let isTreeSquare a b row =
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
                if isTreeSquare a b row then
                    (row, a, b)
        }

    let rects =
        [
            for row in 0 .. input.Length - 1 do
                yield! findRectsInRow row
        ]

    rects |> List.length


let part2 (input: string array) =
    let trees =
        [
            for row in 0 .. input.Length - 1 do
                for col in 0 .. input[row].Length - 1 do
                    if input[row][col] = '#' then
                        col, row
        ]

    let inline isTopLeftSide (x1, y1) (x2, y2) = y1 >= y2 && x1 < x2

    let inline treeAt (col, row) =
        if row >= input.Length || col >= input[row].Length then
            false
        else
            input[row][col] = '#'

    let inline isSquare (x1, y1) (x2, y2) =
        let tilt = y1 - y2
        let length = x2 - x1
        let p3, p4 = (x1 + tilt, y1 + length), (x2 + tilt, y2 + length)
        treeAt p3 && treeAt p4

    [
        for a in trees do
            for b in trees do
                if isTopLeftSide a b && isSquare a b then
                    (a, b)
    ]
    |> List.length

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
