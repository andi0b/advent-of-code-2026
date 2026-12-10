module aoc26.Day09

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

let printingTime grid =
    let time p v =
        match v with
        | '|' -> 2L
        | '-' -> 3L
        | 'F' -> 5L
        | '7' -> 7L
        | 'L' -> 11L
        | 'J' -> 13L
        | _ -> 0L
        * (1L + int64 p.Y + int64 p.X * 1000L)

    grid |> Grid.toSequence |> Seq.sumBy ((<||) time)


// value, inverse, value as point
let L = 0b0001uy, 0b0010uy, pt -1 0
let R = 0b0010uy, 0b0001uy, pt +1 0
let T = 0b0100uy, 0b1000uy, pt 0 -1
let B = 0b1000uy, 0b0100uy, pt 0 +1

let inverseDirection (x: byte) =
    ((x &&& 0b0101uy) <<< 1) ||| ((x >>> 1) &&& 0b0101uy)

let getVal, getChr =
    let table =
        [
            '#', [ (0uy, 0uy, pt 0 0) ]
            '.', [ L; R; T; B ]
            '|', [ T; B ]
            '-', [ L; R ]
            'F', [ B; R ]
            '7', [ B; L ]
            'L', [ T; R ]
            'J', [ T; L ]
        ]
        |> List.map (TupleEx.mapSnd (Seq.map (fun (a, _, _) -> a) >> Seq.reduce (|||)))

    let valMap = table |> Map
    let chrMap = table |> Seq.filter (fun (chr,_) -> chr <> '#' && chr <> '.') |> Seq.map TupleEx.swap |> Map

    (fun x -> Map.find x valMap), (fun x -> Map.tryFind x chrMap)

let repairGrid grid =
    let directions = [ L; R; T; B ]

    let rec solve remaining =
        let mutable next = []

        for p in remaining do
            let possibleChr includeUndefined =
                directions
                |> Seq.map (fun (_, inverse, vector) ->
                    let chr = Grid.at (p + vector) grid
                    let chrV = if chr <> '.' || includeUndefined then getVal chr else 0uy
                    chrV &&& inverse)
                |> Seq.reduce (|||)
                |> inverseDirection
                |> getChr

            match possibleChr false |> Option.orElseWith (fun () -> possibleChr true) with
            | Some chr -> Grid.set chr p grid
            | _ -> next <- p :: next

        if List.length remaining > List.length next then
            solve next

    let undefined = Grid.toSequence grid |> Seq.filter (snd >> (=) '.') |> Seq.map fst |> Seq.toList
    solve undefined

let part1 input =
    let grid = Grid.parse input
    repairGrid grid
    printingTime grid

let part2 (_: string array) = 0

let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example =
        [|
            "...#.."
            "......"
            "F...F."
            "L..7.."
            "......"
            "...#.."
        |]

    let example2 = [|
        ".........."
        ".|.F..|..."
        "..|....-.."
        "...L.F-..J"
        "L...#...-."
        ".....-...|"
        "..7#L..|.."
        "|........."
        "..||..-.-."
        ".........."
    |]

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! 290521

    [<Fact>]
    let ``Part 1 example2`` () = part1 example2 =! 1853455

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 662985

    [<Fact>]
    let ``Part 2 example2`` () = part2 example2 =! 2663193


    [<Fact>]
    let ``print time ex1`` () =
        [| "F-7"; "|#|"; "L-J" |] |> Grid.parse |> printingTime =! 50104

    [<Fact>]
    let ``print time ex2`` () =
        [|
            "F7F-.....7"
            "|||F..|L.."
            "..||FJL-.."
            "...LJF-..J"
            "L..7#L..-7"
            "F..JF-.F7|"
            "|F7#L..|||"
            "|||F...JLJ"
            "||||..---7"
            "LJLJL----J"
        |]
        |> Grid.parse
        |> printingTime
        =! 1853455
