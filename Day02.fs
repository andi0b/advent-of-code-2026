module aoc26.Day02

open System

let waypoints = "roygbv".ToCharArray()

let getWaypointDistance a b =
    let ia, ib =
        waypoints |> Array.findIndex ((=) a), waypoints |> Array.findIndex ((=) b)

    let diff = ib - ia
    if diff > 0 then diff else waypoints.Length + diff

let getColorAt i = waypoints[i % waypoints.Length]

let part1 (input: string) =
    (0, input.Trim())
    ||> Seq.fold (fun p b ->
        let a = getColorAt p
        p + getWaypointDistance a b)


let part2 (input: string) =
    let iof c = Array.findIndex ((=) c) waypoints

    let sorted =
        input.Trim()
        |> Seq.sortWith (fun a b ->
            match a, b with
            | 'r', 'r' -> 0
            | 'r', _ -> -1
            | _, 'r' -> 1
            | _ -> (iof b) - (iof a))
        |> Seq.toArray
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
