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

let check expected actual =
    if actual <> expected then
        failwithf "Expected %A but got %A" expected actual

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

let bound = 1L <<< 52

let initial = [ (-bound, 1L); (bound + 1L, 0L) ]

let getCountAt idx intervals =
    intervals
    |> List.pairwise
    |> List.tryPick (fun ((lo, c), (hi, _)) -> if lo <= idx && idx < hi then Some c else None)
    |> Option.defaultValue 0L

let splitAt value intervals =
    let below = intervals |> List.filter (fun (x, _) -> x < value)
    let above = intervals |> List.filter (fun (x, _) -> x > value)
    below @ [ value, 0L ], (value, getCountAt value intervals) :: above

let combine a b =
    let rec loop acc ca cb a b =
        match a, b with
        | [], [] -> List.rev acc
        | (x, c) :: ra, (y, _) :: _ when x < y -> loop ((x, c + cb) :: acc) c cb ra b
        | (x, _) :: _, (y, c) :: rb when y < x -> loop ((y, ca + c) :: acc) ca c a rb
        | (x, c1) :: ra, (_, c2) :: rb -> loop ((x, c1 + c2) :: acc) c1 c2 ra rb
        | (x, c) :: ra, [] -> loop ((x, c + cb) :: acc) c cb ra []
        | [], (y, c) :: rb -> loop ((y, ca + c) :: acc) ca c [] rb

    loop [] 0L 0L a b

let merge intervals =
    let rec loop acc (a, ca) remaining =
        match remaining with
        | [] -> List.rev ((a, ca) :: acc)
        | (_, cb) :: rest when ca = cb -> loop acc (a, ca) rest
        | (b, cb) :: rest -> loop ((a, ca) :: acc) (b, cb) rest

    match intervals with
    | (x, c) :: rest -> loop [] (x, c) rest
    | [] -> []

check [ (0L, 1L); (10L, 2L); (15L, 1L) ] (merge [ (0L, 1L); (5L, 1L); (8L, 1L); (10L, 2L); (15L, 1L) ])

let add k intervals =
    intervals |> List.map (fun (x, c) -> x + k, c)

let subtract m intervals =
    match intervals with
    | [] -> []
    | (first, _) :: _ ->
        let reflected =
            intervals
            |> List.pairwise
            |> List.map (fun ((_, c), (next, _)) -> m - next + 1L, c)

        List.rev ((m - first + 1L, 0L) :: reflected)

check
    [ (-4503599627368958L, 1L); (1031L, 2L); (1079L, 1L); (4503599627372035L, 0L) ]
    (subtract 1538L [ (-bound, 1L); (460L, 2L); (508L, 1L); (bound + 1L, 0L) ])

let apply instruction intervals =
    let op =
        match instruction.Operation with
        | Addition k -> add k
        | Subtraction m -> subtract m

    match instruction.Condition with
    | None -> op intervals
    | Some(LessThan t) ->
        let below, rest = splitAt t intervals
        combine (op below) rest |> merge
    | Some(GreaterThan t) ->
        let rest, above = splitAt (t + 1L) intervals
        combine rest (op above) |> merge

let partTwo instructions =
    instructions |> List.fold (fun acc i -> apply i acc) initial |> getCountAt 2026L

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

partTwo sample

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day11.txt"))
    |> Seq.map parseInstruction
    |> Seq.toList

partTwo input
