module aoc26.Day01

type SortDirection =
    | Asc
    | Desc

let solve sortDirection input =
    let counted =
        input
        |> Seq.map int
        |> Seq.groupBy id
        |> Seq.map (TupleEx.mapSnd Seq.length)
        |> Seq.toArray

    let sorter =
        match sortDirection with
        | Asc -> Seq.sortBy
        | Desc -> Seq.sortByDescending

    counted |> sorter snd |> Seq.take 3 |> Seq.map fst |> Seq.reduce (*)

let part1 = solve Desc
let part2 = solve Asc

let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example =
        [|
            "57"
            "57"
            "55"
            "57"
            "76"
            "78"
            "57"
            "45"
            "43"
            "78"
            "43"
            "76"
            "43"
            "78"
            "57"
            "45"
            "57"
            "76"
            "43"
            "43"
            "76"
        |]

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! 186276

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 193050
