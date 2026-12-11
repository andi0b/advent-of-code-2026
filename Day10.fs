module aoc26.Day10

open System
open System.Collections.Generic

[<Struct>]
type Point =
    {
        X: int
        Y: int
    }

    override x.ToString() = $"{x.X},{x.Y}"
    static member (+)(a, b) = { X = a.X + b.X; Y = a.Y + b.Y }
    static member (-)(a, b) = { X = a.X - b.X; Y = a.Y - b.Y }
    static member (/)(a, b) = { X = a.X / b; Y = a.Y / b }

let pt x y = { X = x; Y = y }

type Grid = char array array

module Grid =
    let parse: string array -> Grid = Array.map _.ToCharArray()

    let dimensions (grid: Grid) = pt grid[0].Length grid.Length

    let inline inBounds p (grid: Grid) =
        p.X >= 0 && p.Y >= 0 && grid.Length > p.Y && grid[p.Y].Length > p.X

    let inline at p grid =
        if inBounds p grid then grid[p.Y][p.X] else '#'

    let inline set value p grid =
        if inBounds p grid then
            grid[p.Y][p.X] <- value
        else
            failwith "out of bounds"

    let toSequence grid =
        let d = dimensions grid

        seq {
            for x in 0 .. d.X - 1 do
                for y in 0 .. d.Y - 1 do
                    let p = pt x y
                    p, grid |> at p
        }

let parse input =
    input
    |> StringEx.splitS "\n\n"
    |> Array.map (StringEx.splitS "\n")
    |> Array.map Grid.parse

let findRobotsShelters grid =
    grid
    |> Grid.toSequence
    |> Seq.filter (fun (_, v) -> v = '@' || v = 'S')
    |> Seq.toList
    |> List.partition (fun (_, v) -> v = '@')
    |> TupleEx.map (List.map fst)

let allDirections = [| pt 1 0; pt -1 0; pt 0 1; pt 0 -1 |]

let floodFill grid froms =
    let visited =
        froms |> Seq.map (fun r -> KeyValuePair(r, 0)) |> Dictionary<Point, int>

    let rec fill gen =
        let points =
            visited |> Seq.choose (fun kv -> if kv.Value = gen then Some kv.Key else None)

        let adjacent pt = allDirections |> Seq.map ((+) pt)

        let adjacents =
            points
            |> Seq.collect adjacent
            |> Seq.distinct
            |> Seq.filter (fun p ->
                match grid |> Grid.at p with
                | '.'
                | '@' -> true
                | _ -> false)
            |> Seq.toList

        let sthAdded =
            adjacents
            |> List.map (fun a -> visited.TryAdd(a, gen + 1))
            |> List.exists ((=) true)

        if sthAdded then fill (gen + 1) else ()

    fill 0
    visited

let part1 input =
    let solveGrid grid =
        let robots, shelters = findRobotsShelters grid
        let visited = floodFill grid shelters
        robots |> List.map (fun p -> visited[p]) |> List.sum |> int64

    let grids = parse input
    grids |> Seq.map solveGrid |> Seq.reduce (*)

let moveNode (node: Point Set) direction grid =
    node
    |> Seq.map (fun r ->
        match grid |> Grid.at (r + direction) with
        | '#' -> r
        | _ -> (r + direction))
    |> Set

let part2 input =
    let solveGrid grid =
        let robots, shelters = findRobotsShelters grid |> TupleEx.map Set
        let flood = floodFill grid shelters
        let visited = Dictionary<Point Set, int>()

        let scoreNode = Seq.sumBy (fun p -> flood[p])

        let mutable bestLength = Int32.MaxValue

        let rec shortestPath length node =

            let visitedBefore =
                match visited.TryGetValue(node) with
                | true, previous when previous <= length -> true
                | _ ->
                    visited[node] <- length
                    false

            let floodPrune =
                bestLength - length < (node |> Seq.map (fun p -> flood[p]) |> Seq.max)

            let prune = length >= bestLength || visitedBefore || floodPrune

            if not prune then
                if node = shelters then
                    bestLength <- length
                else
                    let nexts =
                        allDirections
                        |> Seq.map (fun d ->
                            let next = moveNode node d grid
                            let score = scoreNode next
                            next,score)
                        |> Seq.sortBy snd

                    for next, _ in nexts do
                        shortestPath (length + 1) next

        shortestPath 0 robots
        bestLength


    let grids = parse input
    grids |> Seq.map solveGrid |> Seq.reduce (*)

let run = runReadAllText part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example =
        [|
            "###################"
            "#@#...#@....#@....#"
            "#.#.#.#.###.#.#####"
            "#...#.#.#.#.#.#...#"
            "#.#####.#.#.#.#.#.#"
            "#....S#...#S#...#S#"
            "###################"
            ""
            "#########################"
            "#@..#.#@....#@..#.#@....#"
            "#.###.#.#####.#.#.#####.#"
            "#.....#.#...#.#.#.#.#...#"
            "#####.#.#.###.###.#.#.###"
            "#....S#....S#....S#....S#"
            "#########################"
            ""
            "#########################"
            "#@..#...#@....#.#@......#"
            "#.#.#.#.#.#####.#.#.#####"
            "#.#...#.#.#.....#.#.....#"
            "#.#######.#.###.#.#####.#"
            "#...#...#.#...#.#.#...#.#"
            "#.#.#.###.###.#.#.###.#.#"
            "#.#....S#.....#S#...#..S#"
            "#########################"
        |]

    [<Fact>]
    let ``Part 1 example`` () =
        String.Join("\n", example) |> part1 =! 48384

    [<Fact>]
    let ``Part 2 example`` () =
        String.Join("\n", example) |> part2 =! 11424
