module aoc26.Day05

open FSharp.HashCollections
open FSharp.Text.RegexProvider

type Pattern = Regex< @"\[(?<inner>[a-z0-9\*/\->]*)\]" >

type Button =
    | Number of int
    | Multiply of int
    | Divide of int
    | Replace of int * int
    | Oct
    | Bksp

let parse input =
    let digit c = int c - int '0'

    [
        for m in Pattern().TypedMatches(input) do
            match m.inner.Value.ToCharArray() with
            | [| x |] -> Number(digit x)
            | [| '*'; x |] -> Multiply(digit x)
            | [| '/'; x |] -> Divide(digit x)
            | [| a; '-'; '>'; b |] -> Replace(digit a, digit b)
            | [| 'o'; 'c'; 't' |] -> Oct
            | [| 'b'; 'k'; 's'; 'p' |] -> Bksp
            | _ -> failwith "err"
    ]

let apply num button =
    match button with
    | Number x -> num * 10 + x
    | Multiply x -> num * x
    | Divide x -> num / x
    | Replace(a, b) -> (string num).Replace(string a, string b) |> int
    | Oct -> $"%o{num}" |> int
    | Bksp -> num / 10


let part1 input =
    let parsed = parse input

    let combinations =
        [
            yield []
            for i in parsed do
                yield [ i ]

                for j in parsed do
                    yield [ i; j ]

                    for k in parsed do
                        yield [ i; j; k ]
        ]

    let results =
        combinations |> List.map (fun buttons -> (0, buttons) ||> List.fold apply)

    results |> List.distinct |> List.sum

let part2 input =
    let parsed = parse input

    let rec solve set =
        let nums =
            set
            |> Seq.collect (fun num -> parsed |> Seq.map (apply num))
            |> Seq.filter (fun num -> num < 10_000)
            |> HashSet.ofSeq

        let set' = HashSet.union set nums

        if (set |> HashSet.count) = (set' |> HashSet.count) then
            set'
        else
            solve set'

    [ 0 ] |> HashSet.ofSeq |> solve |> Seq.sum

let run = runReadAllText part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! 4268

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 35332647
