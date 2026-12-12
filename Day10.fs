module aoc26.Day10

open System
open System.Collections.Generic
open System.Runtime.InteropServices
open System.Runtime.Intrinsics
open System.Runtime.Intrinsics.X86
open FSharp.Stats
open Microsoft.FSharp.NativeInterop
open Spectre.Console


[<Struct; StructLayout(LayoutKind.Sequential)>]
type Point =
    {
        X: sbyte
        Y: sbyte
    }

    override x.ToString() = $"{x.X},{x.Y}"
    static member (+)(a, b) = { X = a.X + b.X; Y = a.Y + b.Y }
    static member (-)(a, b) = { X = a.X - b.X; Y = a.Y - b.Y }
    static member (/)(a, b) = { X = a.X / b; Y = a.Y / b }


let inline pt x y = { X = sbyte x; Y = sbyte y }

type Grid = char array array

module Grid =
    let parse: string array -> Grid = Array.map _.ToCharArray()

    let dimensions (grid: Grid) = pt grid[0].Length grid.Length

    let inline inBounds p (grid: Grid) =
        p.X >= 0y
        && p.Y >= 0y
        && grid.Length > int p.Y
        && grid[int p.Y].Length > int p.X

    let inline at p grid =
        if inBounds p grid then grid[int p.Y][int p.X] else '#'

    let inline set value p grid =
        if inBounds p grid then
            grid[int p.Y][int p.X] <- value
        else
            failwith "out of bounds"

    let toSequence grid =
        let d = dimensions grid

        seq {
            for x in 0y .. d.X - 1y do
                for y in 0y .. d.Y - 1y do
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

type Node = Vector256<int16>

type NodeHelper(grid) =
    do
        let visited = Dictionary<Node, int>()
        ()

    let x, y =
        let dimensions = grid |> Grid.dimensions
        int dimensions.X, int dimensions.Y

    let toIdx point = (int point.Y) * x + (int point.X)

    let toPoint idx =
        {
            X = sbyte (idx % x)
            Y = sbyte (idx / x)
        }

    let toVec (points: Point array) =
        let array = Array.zeroCreate<int16> 16

        for i in 0 .. points.Length-1 do
            array[i] <- toIdx points[i] |> int16

        Vector256.Create(array)

    let map, vectorWidth, robots, shelters =
        let map = Array.zeroCreate (x * y)
        let robots, shelters = findRobotsShelters grid |> TupleEx.map List.toArray
        let flood = floodFill grid shelters

        for kv in flood do
            map[toIdx kv.Key] <- kv.Value + 1

        map, robots.Length, toVec robots, toVec shelters

    let allDirections =
        allDirections
        |> Array.map (fun d -> Array.init 16 (fun i -> if i < vectorWidth then d else pt 0 0) |> toVec)

    member this.Robots = robots
    member this.Shelters = shelters

    member this.gatherMax (node: Vector256<int16>) =
        use ptr = fixed map

        let idxLo = Avx2.ConvertToVector256Int32(node.GetLower())
        let idxHi = Avx2.ConvertToVector256Int32(node.GetUpper())

        let lo = Avx2.GatherVector256(ptr, idxLo, 4uy)
        let hi = Avx2.GatherVector256(ptr, idxHi, 4uy)

        // Reduce 16 values to 8, then to 4
        let m256 = Avx2.Max(lo, hi)
        let m128 = Sse41.Max(m256.GetLower(), m256.GetUpper())

        // Reduce 4 values to 2, then to 1
        let m2 = Sse41.Max(m128, Sse2.Shuffle(m128, 0x4Euy))
        let m1 = Sse41.Max(m2, Sse2.Shuffle(m2, 0xB1uy))

        m1.GetElement(0)

    member this.allPointMovementsScored node =

        let inline gather (ptr: nativeptr<int>) (indices: Vector256<int16>) =
            let idxLo = Avx2.ConvertToVector256Int32(indices.GetLower())
            let idxHi = Avx2.ConvertToVector256Int32(indices.GetUpper())

            let lo = Avx2.GatherVector256(ptr, idxLo, 4uy)
            let hi = Avx2.GatherVector256(ptr, idxHi, 4uy)

            let packed = Avx2.PackSignedSaturate(lo, hi)

            Avx2.Permute4x64(packed.AsInt64(), 0xD8uy).AsInt16()

        allDirections
        |> Array.map (fun d ->
            let moved = node + d

            use ptr = fixed map

            let valuesNode = gather ptr node
            let valuesMoved = gather ptr moved

            let mask = Vector256.GreaterThan(valuesMoved, Vector256<int16>.Zero)

            let result = Vector256.ConditionalSelect(mask, moved, node)

            let valuesResult = Vector256.ConditionalSelect(mask, valuesMoved, valuesNode)

            // Widen before summing to prevent int16 overflow
            let sum =
                Vector256.Sum(
                    Avx2.ConvertToVector256Int32(valuesResult.GetLower())
                    + Avx2.ConvertToVector256Int32(valuesResult.GetUpper())
                )

            struct (result, sum))
        |> Array.sortBy vsnd
        |> Array.map vfst

    //member _.Width = width

    (*
    member this.toPoints(vector: Node) =
        let result = Array.zeroCreate<Point> this.Width

        let source = MemoryMarshal.CreateReadOnlySpan(&vector, 1)

        MemoryMarshal.Cast<Node, Point>(source).Slice(0, this.Width).CopyTo(result.AsSpan())

        result

    member this.toVector(points: Point[]) =
        #nowarn FS0009
        let ptr = NativePtr.stackalloc<sbyte> 32
        let buffer = Span<sbyte>(NativePtr.toVoidPtr ptr, 32)
        #warnon FS0009

        buffer.Clear()
        MemoryMarshal.Cast<Point, sbyte>(points.AsSpan()).CopyTo(buffer)

        Vector256.LoadUnsafe(&buffer[0])

    member this.allNodeMovements2 node grid =
        let points = this.toPoints node
        let moved = Array.zeroCreate<Node> 4

        for i in 0..3 do
            let movedPoints = Array.copy points

            for j in 0 .. points.Length do
                let moved = points[j] + allDirections[i]

                match grid |> Grid.at moved with
                | '#' -> ()
                | _ -> movedPoints[j] <- moved

            moved[i] <- this.toVector movedPoints

        moved

    member this.allPointMovements node grid =
        let points = this.toPoints node

        allDirections
        |> Array.map (fun dir ->
            points
            |> Array.map (fun p ->
                let moved = p + dir

                match grid |> Grid.at moved with
                | '#' -> p
                | _ -> moved))

let moveNode (node: Point Set) direction grid =
    node
    |> Seq.map (fun r ->
        match grid |> Grid.at (r + direction) with
        | '#' -> r
        | _ -> (r + direction))
    |> Set
*)


let part2 input =
    let solveGrid grid =
        let visited = Dictionary<Node, int>()
        let nodeHelper = NodeHelper(grid)

        let shelters = nodeHelper.Shelters

        let mutable bestLength = Int32.MaxValue

        let rec shortestPath length node =

            let inline visitedBefore () =
                match visited.TryGetValue(node) with
                | true, previous when previous <= length -> true
                | _ ->
                    visited[node] <- length
                    false

            let inline floodPrune () =
                bestLength - length < (nodeHelper.gatherMax node)

            let prune = length >= bestLength || floodPrune () || visitedBefore ()

            if not prune then
                if node = shelters then
                    bestLength <- length
                else
                    let nexts = nodeHelper.allPointMovementsScored node

                    for next in nexts do
                        shortestPath (length + 1) next

        shortestPath 0 nodeHelper.Robots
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
