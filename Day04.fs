module aoc26.Day04

let colors = "roygbv" |> Seq.toList

let checkSequence (barcode: char array) (sequence: char array) =

    let rec loop i =
        match sequence[i % sequence.Length], barcode[i] with
        | _, '?' -> true
        | a, b -> a = b
        |> function
            | false -> false
            | true when i + 1 = barcode.Length -> true
            | true -> loop (i + 1)


    loop 0

let minimalSequenceSize (expected: string) =

    let expectedR = expected.ToCharArray()

    let rec buildSequence (prefixes: char array list) =
        let offset = prefixes.Head.Length

        printfn $"Offset: {offset}, prefix length: {prefixes.Length}"

        let nextChar =
            match expectedR[offset] with
            | '?' -> colors
            | x -> [ x ]

        let prefixes' =
            prefixes
            |> List.collect (fun p -> nextChar |> List.map (fun c -> Array.append p [| c |]))

        match (prefixes' |> List.tryFind (checkSequence expectedR)) with
        | Some result -> result
        | None when offset + 1 = expected.Length -> failwith "no mathcing prefix found, theres a bug!"
        | None -> buildSequence prefixes'

    let matchingSeq = buildSequence [ [||] ]
    dprintfn $"matching sequence for {expected} found, it's {System.String(matchingSeq)}"
    matchingSeq.Length

let part1 input =
    input |> Seq.map minimalSequenceSize |> Seq.sum

let part2 input =
    input |> Array.reduce (+) |> minimalSequenceSize

let run = runReadAllLines part1 part2

module tests =
    open Swensen.Unquote
    open Xunit



    [<Fact>]
    let ``Part 1 examples`` () =
        test <@ minimalSequenceSize "rgbrgbrgbr" = 3 @>
        test <@ minimalSequenceSize "?rv" = 2 @>
        test <@ minimalSequenceSize "o??v???y" = 5 @>
        test <@ minimalSequenceSize "??bg?v??" = 4 @>
        test <@ minimalSequenceSize "??b?????" = 1 @>
        test <@ minimalSequenceSize "???" = 1 @>

    let example =
        [|
            "rro??"
            "?g"
            "?g???"
            "??r?????"
            "??g?"
            "??"
            "yy?v?o"
            "???v"
            "b?g??"
            "?y??v?or"
            "????r?o"
            "??"
            "?????"
            "?r??v?r"
        |]

    [<Fact>]
    let ``Part 2 example`` () = part2 example =! 16
