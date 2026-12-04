module aoc26.Day04

let minimalSequenceSize (expected: string) =

    // find possible pattern characters at each index by assumed pattern length
    // a working pattern must have exactly one possible character at each position
    let find len =
        seq {
            for offset in 0 .. len - 1 do
                let possibleChars =
                    seq {
                        for i in offset..len .. expected.Length - 1 do
                            expected[i]
                    }
                    |> Seq.distinct
                    |> Seq.toList

                match possibleChars with
                | [ x ] -> [ x ]
                | [ '?'; x ] -> [ x ]
                | [ x; '?' ] -> [ x ]
                | l -> l
        }

    let rec loop i =
        if find i |> Seq.forall (fun chars -> chars.Length = 1) then
            i
        else
            loop (i + 1)

    loop 1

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
