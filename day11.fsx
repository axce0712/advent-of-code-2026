open System
open System.IO

type Operation =
    | Addition of int64
    | Subtraction of Minuend: int64

type Condition =
    | GreaterThan of int64
    | LessThan of int64

type Instruction =
    {
        Operation: Operation
        Condition: Option<Condition>
    }

type Interval = { Start: Int64; Count: Int64 }

let parseInstruction (line: string) =
    let span = line.AsSpan().Slice("acc = ".Length)
    let ifIndex = span.IndexOf(" if ".AsSpan())
    let expression = if ifIndex < 0 then span else span.Slice(0, ifIndex)

    let operation =
        if expression.StartsWith("acc + ".AsSpan()) then
            Addition(Int64.Parse(expression.Slice("acc + ".Length)))
        else
            let i = expression.IndexOf(" - acc".AsSpan())

            if i < 0 then
                failwithf $"Cannot parse: %s{line}"

            Subtraction(Int64.Parse(expression.Slice(0, i)))

    let condition =
        if ifIndex < 0 then
            None
        else
            let c = span.Slice(ifIndex + " if ".Length)
            let value = Int64.Parse(c.Slice("acc < ".Length))

            if c.StartsWith("acc < ".AsSpan()) then
                Some(LessThan value)
            elif c.StartsWith("acc > ".AsSpan()) then
                Some(GreaterThan value)
            else
                failwithf $"Cannot parse condition: %s{line}"

    {
        Operation = operation
        Condition = condition
    }

let accumulate (start: int64) (instructions: List<Instruction>) =
    let apply operation value =
        match operation with
        | Addition x -> value + x
        | Subtraction x -> x - value

    instructions
    |> List.fold
        (fun acc i ->
            match i.Condition with
            | None -> apply i.Operation acc
            | Some(LessThan x) -> if acc < x then apply i.Operation acc else acc
            | Some(GreaterThan x) -> if acc > x then apply i.Operation acc else acc)
        start

let partOne (instructions: List<Instruction>) = accumulate 2026 instructions

module Interval =
    let getCountAt idx intervals =
        intervals
        |> List.pairwise
        |> List.tryPick (fun (i1, i2) ->
            if i1.Start <= idx && idx < i2.Start then
                Some i1.Count
            else
                None)
        |> Option.defaultValue 0L

    let splitAt value intervals =
        let below = intervals |> List.filter (fun i -> i.Start < value)
        let above = intervals |> List.filter (fun i -> i.Start > value)

        below @ [ { Start = value; Count = 0L } ],
        {
            Start = value
            Count = getCountAt value intervals
        }
        :: above

    let combine a b =
        let rec loop acc ca cb a b =
            match a, b with
            | [], [] -> List.rev acc
            | i1 :: ra, i2 :: _ when i1.Start < i2.Start ->
                loop ({ i1 with Count = i1.Count + cb } :: acc) i1.Count cb ra b
            | i1 :: _, i2 :: rb when i2.Start < i1.Start ->
                loop ({ i2 with Count = i2.Count + ca } :: acc) ca i2.Count a rb
            | i1 :: ra, i2 :: rb -> loop ({ i1 with Count = i1.Count + i2.Count } :: acc) i1.Count i2.Count ra rb
            | i1 :: ra, [] -> loop ({ i1 with Count = i1.Count + cb } :: acc) i1.Count cb ra []
            | [], i2 :: rb -> loop ({ i2 with Count = ca + i2.Count } :: acc) ca i2.Count [] rb

        loop [] 0L 0L a b

    let merge intervals =
        let rec loop acc i1 remaining =
            match remaining with
            | [] -> List.rev (i1 :: acc)
            | i2 :: rest when i1.Count = i2.Count -> loop acc i1 rest
            | i2 :: rest -> loop (i1 :: acc) i2 rest

        match intervals with
        | i1 :: rest -> loop [] i1 rest
        | [] -> []

    let add k intervals =
        intervals |> List.map (fun i -> { i with Start = i.Start + k })

    let subtract m intervals =
        match intervals with
        | [] -> []
        | i :: _ ->
            let reflected =
                intervals
                |> List.pairwise
                |> List.map (fun (i1, i2) -> { i1 with Start = m - i2.Start + 1L })

            List.rev ({ Start = m - i.Start + 1L; Count = 0L } :: reflected)

let apply instruction intervals =
    let op =
        match instruction.Operation with
        | Addition k -> Interval.add k
        | Subtraction m -> Interval.subtract m

    match instruction.Condition with
    | None -> op intervals
    | Some(LessThan t) ->
        let below, rest = Interval.splitAt t intervals
        Interval.combine (op below) rest |> Interval.merge
    | Some(GreaterThan t) ->
        let rest, above = Interval.splitAt (t + 1L) intervals
        Interval.combine rest (op above) |> Interval.merge

let partTwo instructions =
    let bound = 1L <<< 52
    let start = [ { Start = -bound; Count = 1L }; { Start = bound + 1L; Count = 0L } ]

    instructions
    |> List.fold (fun acc i -> apply i acc) start
    |> Interval.getCountAt 2026L

let sample =
    "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359"
        .Split('\n', StringSplitOptions.RemoveEmptyEntries)
    |> Array.map parseInstruction
    |> Array.toList

partOne sample

partTwo sample

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day11.txt"))
    |> Seq.map parseInstruction
    |> Seq.toList

partOne input

partTwo input
