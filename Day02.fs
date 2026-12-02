module aoc26.Day02

open System

let waypoints = "roygbv".ToCharArray()
let iof c = Array.findIndex ((=) c) waypoints

let part1 (input: string) =
    let distance a b =
        let diff = iof b - iof a
        if diff > 0 then diff else waypoints.Length + diff

    let colorAt i = waypoints[i % waypoints.Length]

    (0, input.Trim())
    ||> Seq.fold (fun pos next -> pos + distance (colorAt pos) next)

let part2 (input: string) =
    let sorted =
        input.Trim().ToCharArray()
        |> Array.sortWith (fun a b ->
            match a, b with
            | 'r', 'r' -> 0
            | 'r', _ -> -1
            | _, 'r' -> 1
            | _ -> iof b - iof a)
        |> String

    part1 sorted

let run = runReadAllText part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    [<Fact>]
    let ``Part 1 example`` () =
        part1 "obbvb" =! 16
        part1 "roygbv" =! 11
        part1 "vbgyor" =! 30
        part1 "vvvvvv" =! 35

    [<Fact>]
    let ``Part 2 example`` () =
        part2 "rybryb" =! 32
        part2 "vrvbvg" =! 33
        part2 "groovyyoyo" =! 55
        part2 "roygbvroygbvroygbv" =! 103
