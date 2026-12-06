module aoc26.Day05

open FSharp.Text.RegexProvider

type Pattern = Regex< @"\[(?<inner>[a-z0-9\*/\->]*)\]" >

let parse input =
    let digit c = int c - int '0'

    Pattern().TypedMatches(input)
    |> Seq.map _.inner.Value.ToCharArray()
    |> Seq.map (function
        | [| x |] -> fun num -> num * 10 + digit x
        | [| '*'; x |] -> fun num -> num * digit x
        | [| '/'; x |] -> fun num -> num / digit x
        | [| a; '-'; '>'; b |] -> fun num -> (string num).Replace(a, b) |> int
        | [| 'o'; 'c'; 't' |] -> fun num -> $"%o{num}" |> int
        | [| 'b'; 'k'; 's'; 'p' |] -> fun num -> num / 10
        | _ -> failwith "err")
    |> Seq.toList


let part1 input =
    let buttons = parse input

    let combinations =
        [
            yield []
            for i in buttons do
                yield [ i ]

                for j in buttons do
                    yield [ i; j ]

                    for k in buttons do
                        yield [ i; j; k ]
        ]

    let results = combinations |> List.map (List.fold (|>) 0)
    results |> List.distinct |> List.sum

let part2 input =
    let buttons = parse input

    let rec solve results nums =
        let nums' =
            nums
            |> Seq.collect (fun num -> buttons |> Seq.map ((|>) num))
            |> Seq.filter (fun num -> num < 10_000 && results |> Set.contains num |> not)
            |> Set.ofSeq

        let results' = Set.union nums' results
        if nums'.IsEmpty then results' else solve results' nums'

    solve Set.empty ([ 0 ] |> Set) |> Seq.sum

let run = runReadAllText part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example = "[9] [*9] [/2] [1->9] [oct] [bksp]"

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! 4268

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 35332647
