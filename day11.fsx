open System
open System.IO

type Range = { Min: int64; Max: int64 }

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

type Interval = { Range: Range; Count: Int64 }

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

let mapInf (negInf, posInf) f x =
    match x with
    | Int64.MinValue -> negInf
    | Int64.MaxValue -> posInf
    | x -> f x

module Range =
    let unbound =
        {
            Min = Int64.MinValue
            Max = Int64.MaxValue
        }

    let map f range =
        { Min = f range.Min; Max = f range.Max }

    let trySplitAt value range =
        if value < range.Min || value > range.Max then
            None
        else
            Some({ Min = range.Min; Max = value - 1L }, { Min = value; Max = range.Max })

    let isBetween value range =
        range.Min <= value && value <= range.Max

    let isOverlapping range1 range2 =
        not (range1.Max < range2.Min || range2.Max < range1.Min)

module Interval =
    let unbound = { Range = Range.unbound; Count = 1 }

    let private increment = mapInf (Int64.MinValue, Int64.MaxValue) ((+) 1L)

    let normalizeMany (intervals: List<Interval>) : List<Interval> =
        let points =
            intervals
            |> Seq.collect (fun i -> [ i.Range.Min; increment i.Range.Max ])
            |> Seq.distinct
            |> Seq.sort
            
        let normalized =
            points
            |> Seq.pairwise
            |> Seq.map (fun (lo, hi) ->
                let count =
                    intervals
                    |> List.sumBy (fun i -> if Range.isBetween lo i.Range then i.Count else 0L)

                {
                    Range =
                        {
                            Min = lo
                            Max = if hi = Int64.MaxValue then hi else hi - 1L
                        }
                    Count = count
                })
            |> Seq.filter (fun i -> i.Count > 0)
        
        let merged =
            normalized
            |> Seq.fold
                (fun acc i ->
                    match acc with
                    | prev :: rest when prev.Count = i.Count && increment prev.Range.Max = i.Range.Min ->
                        { prev with
                            Interval.Range.Max = i.Range.Max
                        }
                        :: rest
                    | _ -> i :: acc)
                []
        
        List.rev merged

let applyOperation operation range =
    match operation with
    | Addition value -> Range.map (mapInf (Int64.MinValue, Int64.MaxValue) ((+) value)) range
    | Subtraction value ->
        {
            Min = mapInf (Int64.MaxValue, Int64.MinValue) (fun x -> value - x) range.Max
            Max = mapInf (Int64.MaxValue, Int64.MinValue) (fun x -> value - x) range.Min
        }

applyOperation (Addition 15) { Min = 0; Max = 10 }
applyOperation (Subtraction 15) { Min = 2; Max = 8 }

let applyInstruction instruction interval =
    match instruction.Condition with
    | None ->
        [
            { interval with
                Range = applyOperation instruction.Operation interval.Range
            }
        ]
    | Some(LessThan x) ->
        match Range.trySplitAt x interval.Range with
        | Some(r1, r2) ->
            [
                { interval with
                    Range = applyOperation instruction.Operation r1
                }
                { interval with Range = r2 }
            ]
        | None ->
            if x > interval.Range.Max then
                [
                    { interval with
                        Range = applyOperation instruction.Operation interval.Range
                    }
                ]
            else
                [ interval ]
    | Some(GreaterThan x) ->
        match Range.trySplitAt (x + 1L) interval.Range with
        | Some(r1, r2) ->
            [
                { interval with Range = r1 }
                { interval with
                    Range = applyOperation instruction.Operation r2
                }
            ]
        | None ->
            if x < interval.Range.Min then
                [
                    { interval with
                        Range = applyOperation instruction.Operation interval.Range
                    }
                ]
            else
                [ interval ]

let step instruction intervals =
    intervals
    |> List.collect (applyInstruction instruction)
    |> Interval.normalizeMany

let partTwo instructions =
    let intervals =
        instructions
        |> List.fold (fun acc instruction -> step instruction acc) [ Interval.unbound ]

    let intervalWith2026 =
        intervals |> List.find (fun i -> Range.isBetween 2026 i.Range)

    intervalWith2026.Count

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
