module aoc26.Day03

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

let part2 input = 0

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
    let ``Part 2 example`` () = 1 =! 0
