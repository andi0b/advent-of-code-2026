open System
open System.Diagnostics
open System.IO
open System.Net.Http
open System.Reflection
open FSharp.Text.RegexProvider
open Spectre.Console
open aoc26

[<assembly: Xunit.CaptureTrace>]
[<assembly: Xunit.CaptureConsole>]
do ()

let year = "2026"
let inputDirectory = "inputs"

let inputPath day =
    Path.Combine(inputDirectory, $"day%02u{day}.txt")

let hasInput day =
    let path = inputPath day

    File.Exists path
    && (File.ReadLines path
        |> Seq.tryHead
        |> Option.exists ((<>) "Puzzle inputs differ by user.  Please log in to get your puzzle input."))

module Con =
    type MyChristmasSpinner() =
        inherit Spinner()
        override this.Frames = [ "⣷ 🌲"; "⣯ 🌲"; "⣟ 🌲"; "⡿ 🌲"; "⢿ 🎄"; "⣻ 🎄"; "⣽ 🎄"; "⣾ 🎄" ]
        override this.Interval = TimeSpan.FromMilliseconds 100L
        override this.IsUnicode = true

    let printHeader title =
        AnsiConsole.MarkupLine ""
        AnsiConsole.MarkupLine ""
        FigletText($"Advent of Code {year}").Color(Color.Yellow) |> AnsiConsole.Write
        Rule("🎄 " + title).LeftJustified().RuleStyle("red") |> AnsiConsole.Write

    let printResultTable day (part1Result, part1Ms) (part2Result, part2Ms) =
        let table =
            Table()
                .Title($"[bold red]D[/][bold gold1]a[/][bold green]y[/] [bold gold1]{day}[/]")
                .RoundedBorder()
                .HideHeaders()
                .AddColumn(TableColumn("").Width(12))
                .AddColumn(TableColumn("Result").Width(60))
                .AddColumn(TableColumn("Time").RightAligned().Width(12))
                .AddRow("[bold silver]Part 1[/]", part1Result, part1Ms |> sprintf "%d [dim]ms[/]")
                .AddRow("[bold gold1]Part 2[/]", part2Result, part2Ms |> sprintf "%d [dim]ms[/]")

        AnsiConsole.Write table

let downloadAllDays dayNumbers =

    let dotEnv path =
        if File.Exists path then
            let vars =
                File.ReadAllLines(path)
                |> Array.map (StringEx.splitC '=')
                |> Array.choose (function
                    | [| key; value |] -> Some(key, value)
                    | _ -> None)

            for key, value in vars do
                Environment.SetEnvironmentVariable(key, value)

    dotEnv ".env"
    Directory.CreateDirectory(inputDirectory) |> ignore

    let httpClient =
        let handler = new HttpClientHandler(UseCookies = false)
        let client = new HttpClient(handler)
        let sessionKey = Environment.GetEnvironmentVariable("AOC_SESSION")
        client.DefaultRequestHeaders.Add("Cookie", $"session={sessionKey}")
        client

    let downloadInput day =
        task {
            let! response =
                httpClient.GetAsync($"https://adventofcode.com/{year}/day/{day}/input")

            response.EnsureSuccessStatusCode() |> ignore
            use stream = response.Content.ReadAsStream()
            use fileStream = File.Create(inputPath day)
            stream.CopyTo(fileStream)
        }

    AnsiConsole
        .Status()
        .StartAsync(
            "preparing inputs...",
            fun ctx ->
                task {
                    if Environment.GetEnvironmentVariable("AOC_SESSION") |> String.IsNullOrWhiteSpace then
                        AnsiConsole.MarkupLine "Skipping input download, because AOC_SESSION is unset"
                    else
                        for day in dayNumbers do
                            if not (hasInput day) then
                                ctx.Status <- $"Downloading input for Day {day}"
                                let! downloadResult = downloadInput day |> Task.catch

                                AnsiConsole.MarkupLineInterpolated(
                                    match downloadResult with
                                    | Ok _ -> $"Input for Day {day} [green]downloaded[/]"
                                    | Error e ->
                                        $"Input for Day {day} [red]download failed[/]: {e.GetType().Name}: {e.Message}"
                                )

                        AnsiConsole.MarkupLine ""
                }
        )

type DayRegex = Regex< @"\ADay(?<num>[0-9]{2})\z" >

let days =

    let dayModules =
        Assembly.GetExecutingAssembly().GetTypes()
        |> Array.filter (fun t ->
            t.IsClass
            && t.IsAbstract
            && t.IsSealed
            && t.IsPublic
            && (t.DeclaringType = null)) // Ensure it's a top-level module
        |> Array.choose (fun t ->
            DayRegex().TryTypedMatch(t.Name)
            |> Option.bind (fun m ->
                let day = int m.num.Value
                if day >= 1 && day <= 25 then Some(day, t) else None))
        |> Map

    dayModules
    |> Map.map (fun day t ->
        let flags = BindingFlags.Public ||| BindingFlags.Static

        match t.GetMethod("get_run", flags) with
        | NonNull getter ->
            fun () ->
                match getter.Invoke(null, [||]) with
                | :? (string -> (unit -> string) * (unit -> string)) as run -> run (inputPath day)
                | _ -> failwith $"Type {t.Name}.get_run returned null or an unexpected type"
        | Null ->
            match t.GetMethod("run", flags) with
            | NonNull methodInfo ->
                fun () ->
                    match methodInfo.Invoke(null, [| inputPath day |]) with
                    | :? ((unit -> string) * (unit -> string)) as parts -> parts
                    | _ -> failwith $"Type {t.Name}.run returned null or an unexpected type"
            | Null -> failwith $"Type {t.Name} doesn't have a method 'run'")


let runDays days =
    let runPart partImpl =
        let sw = Stopwatch.StartNew()
        let result = partImpl ()
        sw.Stop()
        result, sw.ElapsedMilliseconds

    AnsiConsole
        .Status()
        .Spinner(Con.MyChristmasSpinner())
        .Start(
            "running",
            fun ctx ->
                for day, impl in days do

                    AnsiConsole.WriteLine ""
                    AnsiConsole.WriteLine ""
                    AnsiConsole.WriteLine ""

                    if not (hasInput day) then
                        AnsiConsole.MarkupLineInterpolated
                            $"[yellow]Skipping Day {day}:[/] no puzzle input in {inputPath day}"
                    else
                        ctx.Status <- $"[bold white]Running Day[/] [bold gold1]{day}[/] [bold silver]Part 1[/]"

                        let part1Impl, part2Impl = impl ()
                        let part1 = runPart part1Impl

                        ctx.Status <- $"[bold white]Running Day[/] [bold gold1]{day}[/] [bold gold1]Part 2[/]"
                        let part2 = runPart part2Impl

                        Con.printResultTable day part1 part2
        )

open TryParser

[<EntryPoint>]
let Main args =
    (downloadAllDays (Map.keys days)).Wait()

    let discovered = days |> Map.toList |> List.rev

    match args with
    | [| Int day |] when day > 0 && day <= 25 ->

        match Map.tryFind day days with
        | Some implementation ->
            Con.printHeader $"[gold1]Running[/] [gold1 bold]day {day}[/]"
            runDays [ (day, implementation) ]
            0

        | None ->
            Con.printHeader $"[red bold]Could not find an implementation for day {day}[/]"
            1

    | [| "latest" |]
    | [||] when List.isEmpty discovered ->
        Con.printHeader "[red bold]No day implementations found[/]"
        1

    | [| "latest" |] ->
        let day, implementation = List.head discovered
        Con.printHeader $"[gold1]Running[/] [gold1 bold]latest[/] [gold1](day {day})[/]"
        runDays [ day, implementation ]
        0

    | [||] ->
        Con.printHeader $"[gold1]Running[/] [gold1 bold]all {days.Count} implemented days[/]"
        runDays discovered
        0

    | _ ->
        Con.printHeader $"[red bold]Expect either a number, 'latest' or no parameters[/]"
        1
