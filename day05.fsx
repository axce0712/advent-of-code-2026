open System
open System.IO

type Button =
    | Append of int
    | Multiply of int
    | Divide of int
    | Replace of int * int
    | Oct
    | Bksp

let parseButton (span: ReadOnlySpan<char>) : Button =
    let trimmed = span.TrimStart('[').TrimEnd(']')

    if trimmed.SequenceEqual("oct".AsSpan()) then
        Oct
    else if trimmed.SequenceEqual("bksp".AsSpan()) then
        Bksp
    else if trimmed.StartsWith('*') then
        Multiply(Int32.Parse(trimmed.Slice(1)))
    else if trimmed.StartsWith('/') then
        Divide(Int32.Parse(trimmed.Slice(1)))
    else
        let arrow = trimmed.IndexOf("->".AsSpan())

        if arrow >= 0 then
            Replace(Int32.Parse(trimmed.Slice(0, arrow)), Int32.Parse(trimmed.Slice(arrow + 2)))
        else
            Append(Int32.Parse(trimmed))

let check expected actual =
    if actual <> expected then
        failwithf "Expected %A but got %A" expected actual

check (Append 9) (parseButton ("[9]".AsSpan()))
check (Multiply 9) (parseButton ("[*9]".AsSpan()))
check (Divide 2) (parseButton ("[/2]".AsSpan()))
check (Replace(1, 9)) (parseButton ("[1->9]".AsSpan()))
check (Oct) (parseButton ("[oct]".AsSpan()))
check (Bksp) (parseButton ("[bksp]".AsSpan()))

let parse (input: string) =
    let span = input.AsSpan()
    let mutable enumerator = span.Split(' ')
    let result = ResizeArray()

    while enumerator.MoveNext() do
        let struct (offset, length) = enumerator.Current.GetOffsetAndLength(span.Length)
        let button = parseButton (span.Slice(offset, length))
        result.Add(button)

    List.ofSeq result

let replaceDigit (x, y) (value: int) =
    let rec loop acc n value =
        if value = 0 then
            acc
        else
            let a = value % 10
            let b = if a = x then y else a
            loop (acc + b * n) (n * 10) (value / 10)

    if value = 0 then
        if x = 0 then y else 0
    else
        loop 0 1 value

check 808 (replaceDigit (1, 8) 101)
check 8 (replaceDigit (0, 8) 0)
check 18 (replaceDigit (0, 8) 10)

let toOct value =
    let rec loop acc n value =
        if value = 0 then
            acc
        else
            loop (acc + (value % 8) * n) (n * 10) (value / 8)

    loop 0 1 value

let apply (button: Button) (value: int) : int =
    match button with
    | Append x -> value * 10 + x
    | Multiply x -> value * x
    | Divide x -> value / x
    | Replace (x, y) -> replaceDigit (x, y) value
    | Oct -> toOct value
    | Bksp -> value / 10

check 33 (apply (Append 3) 0 |> apply (Append 3))
check 0 (apply (Multiply 11) 0)
check 1353 (apply (Multiply 11) 123)
check 2 (apply (Divide 7) 118 |> apply (Divide 7))
check 808 (apply (Replace(1, 8)) 101)
check 173 (apply Oct 123)
check 0 (apply Bksp 26 |> apply Bksp |> apply Bksp)

let guard (minInclusive, maxInclusive) fallback value =
    if minInclusive <= value && value <= maxInclusive then
        value
    else
        fallback

let applyWithGuard (button: Button) (value: int) : int =
    let newValue = apply button value
    guard (0, 9999) value newValue

check 8192 (applyWithGuard (Multiply 2) 4096)
check 8192 (applyWithGuard (Multiply 2) 8192)

let getStart buttons =
    buttons
    |> Seq.choose (fun b ->
        let value = apply b 0
        if value > 0 then Some value else None)
    |> Set.ofSeq

let step (apply: Button -> int -> int) (buttons: list<Button>) (values: Set<int>) : Set<int> =
    seq {
        for value in values do
            for button in buttons do
                apply button value
    }
    |> Set.ofSeq

let partOne (buttons: list<Button>) =
    let rec loop acc n candidates =
        if n = 0 then
            acc
        else
            let next = step apply buttons candidates
            loop (Set.union next acc) (n - 1) next

    let start = getStart buttons
    let all = loop start 2 start
    Seq.sum all

let partTwo (buttons: list<Button>) =
    let rec loop acc candidates =
        if Set.isEmpty candidates then
            acc
        else
            let nextValues = step applyWithGuard buttons candidates
            loop (Set.union nextValues acc) (Set.difference nextValues acc)

    let start = getStart buttons
    let all = loop start start
    Seq.sum all

let sample = parse "[9] [*9] [/2] [1->9] [oct] [bksp]"

getStart sample

partOne sample

partTwo sample

let input =
    File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day05.txt"))

let buttons = parse input

partOne buttons

partTwo buttons
