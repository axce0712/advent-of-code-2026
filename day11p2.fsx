open System

type Range = { Min: int; Max: int }

type Operation =
    | Addition of int
    | Subtraction of Minuend: int

type Condition =
    | GreaterThan of int
    | LessThan of int

type Instruction =
    {
        Operation: Operation
        Condition: Option<Condition>
    }

type Interval = { Range: Range; Count: int }

let guardInfinite f x =
    if x = Int32.MinValue || x = Int32.MaxValue then x else f x

module Range =
    let unbound =
        {
            Min = Int32.MinValue
            Max = Int32.MaxValue
        }

    let map f range =
        { Min = f range.Min; Max = f range.Max }

    let flip range = { Min = range.Max; Max = range.Min }

    let trySplitAt value range =
        if value < range.Min || value > range.Max then
            None
        else
            Some({ Min = range.Min; Max = value - 1 }, { Min = value; Max = range.Max })

    let isBetween value range =
        range.Min <= value && value <= range.Max

    let isOverlapping range1 range2 =
        not (range1.Max < range2.Min || range2.Max < range1.Min)

module Interval =
    let unbound = { Range = Range.unbound; Count = 1 }

    let normalize { Range = r1; Count = c1 } { Range = r2; Count = c2 } =
        let points =
            [
                r1.Min
                (guardInfinite ((+) 1) r1.Max)
                r2.Min
                (guardInfinite ((+) 1) r2.Max)
            ]

        points
        |> Seq.distinct
        |> Seq.sort
        |> Seq.pairwise
        |> Seq.map (fun (min, max) ->
            let hit1 = Range.isBetween min r1 || Range.isBetween (max - 1) r1
            let hit2 = Range.isBetween min r2 || Range.isBetween (max - 1) r2
            let counts = (if hit1 then c1 else 0) + (if hit2 then c2 else 0)

            {
                Range = { Min = min; Max = max - 1 }
                Count = counts
            })
        |> Seq.toList

let applyOperation operation range =
    match operation with
    | Addition value -> Range.map (guardInfinite ((+) value)) range
    | Subtraction value -> range |> Range.flip |> Range.map (guardInfinite (fun x -> value - x))

applyOperation (Addition 15) { Min = 0; Max = 10 }
applyOperation (Subtraction 15) { Min = 2; Max = 8 }

let applyInstruction instruction range =
    match instruction.Condition with
    | None -> [ applyOperation instruction.Operation range ]
    | Some(LessThan x) ->
        match Range.trySplitAt x range with
        | Some(r1, r2) -> [ applyOperation instruction.Operation r1; r2 ]
        | None -> [ range ]
    | Some(GreaterThan x) ->
        match Range.trySplitAt x range with
        | Some(r1, r2) -> [ r1; applyOperation instruction.Operation r2 ]
        | None -> [ range ]

applyInstruction
    {
        Operation = Addition 48
        Condition = Some(LessThan 460)
    }
    Range.unbound
