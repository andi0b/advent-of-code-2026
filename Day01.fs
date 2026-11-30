module aoc26.Day01

let part1 (_: string array) = 0

let part2 (_: string array) = 0

let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example = [||]

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! 0

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 0
