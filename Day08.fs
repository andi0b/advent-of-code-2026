module aoc26.Day08

open System
open System.Collections.Generic

let parse (input: string array) =
    let values = input |> Array.map (StringEx.splitC ' ' >> Array.last)
    values[0], int values[1], int values[2]

let part1 input =
    let seed, start, length = parse input

    let buffer = List<char>(seed.ToCharArray())

    let mutable i = 0

    while (buffer.Count < start + length) do
        let slice = buffer.Slice(i, i + 1)

        for c in slice |> Seq.rev do
            buffer.Add c

        i <- i + 1

    let password = buffer.Slice(start - 1, length)

    String(password.ToArray())


let inline inverseTriangular t =
    (sqrt (8.0 * float t + 1.0) - 1.0) / 2.0

let inline triangular t =
    let one = LanguagePrimitives.GenericOne
    let two = one + one
    (t * (t + one)) / two

let solveFast (seed: string) (start: int64) (length: int64) =

    // how many iterations we need to generate the full buffer that contains the password
    let iterationsForPassword =
        inverseTriangular (start + length - (int64 seed.Length)) |> ceil |> int

    // how long the buffer needs to be at least, so it contains the reversed password
    let bufferLength =
        seed.Length
        + ((iterationsForPassword - 1) * 2
           |> inverseTriangular
           |> ceil
           |> triangular
           |> floor
           |> int)

    // how many iterations we need to fill the buffer
    let iterationsForBuffer =
        inverseTriangular (bufferLength - seed.Length) |> ceil |> int

    let buffer = Array.zeroCreate<char> bufferLength
    seed.AsSpan().CopyTo(buffer.AsSpan())

    for i in 0 .. iterationsForBuffer - 1 do
        let source = buffer.AsSpan(i, i + 1)
        let dest = buffer.AsSpan(triangular i + seed.Length, i + 1)
        source.CopyTo(dest)

        if i > 0 then
            MemoryExtensions.Reverse(dest)

    // this span holds the last iterations values (where the password is inside), and the values get reversed
    let refBuf = buffer.AsSpan(iterationsForPassword - 1, iterationsForPassword)
    refBuf.Reverse()

    let bufferOffset =
        triangular (iterationsForPassword - 1 |> int64) + int64 seed.Length

    String(refBuf.Slice(int (start - 1L - bufferOffset), int length))

let part2 input =
    let seed, start, length = parse input
    solveFast seed (100_000_000_000_000L + int64 start) length


let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit

    let example = [| "Seed: abcde"; "Password start: 60"; "Password length: 8" |]

    [<Fact>]
    let ``Part 1 example`` () = part1 example =! "dceacbed"

    [<Fact>]
    let ``solve fast test`` () =
        let example = [| "Seed: abcde"; "Password start: 61"; "Password length: 7" |]
        let seed, start, length = parse example
        solveFast seed start length =! "ceacbed"

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! "edebcaac"
