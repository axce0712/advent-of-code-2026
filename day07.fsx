open System
open System.IO

let check expected actual =
    if actual <> expected then
        failwithf "Expected %A but got %A" expected actual

type Instruction =
    | At of x: int * y: int
    | From of location: string * d: (int * int)
    | Between of location1: string * location2: string

let parseInstruction (line: string) : (string * Instruction) =
    let mutable span = line.AsSpan()
    let isIdx = span.IndexOf(" is ")
    let location = span.Slice(0, isIdx).ToString()
    span <- span.Slice(isIdx + " is ".Length)

    let instruction =
        if span.StartsWith("at") then
            span <- span.Slice(3)
            let commaIdx = span.IndexOf(",")
            let x = Int32.Parse(span.Slice(0, commaIdx))
            span <- span.Slice(commaIdx + 1)
            let y = Int32.Parse(span)
            At(x, y)
        else if span.StartsWith("between") then
            span <- span.Slice("between".Length + 1)
            let andIdx = span.IndexOf(" and ")
            let location1 = span.Slice(0, andIdx).ToString()
            let location2 = span.Slice(andIdx + " and ".Length).ToString()
            Between(location1, location2)
        else
            let fromIdx = span.IndexOf(" from ")

            if fromIdx < 0 then
                failwithf "Unable to parse line for '%s'" line
            else
                let deltaSpan = span.Slice(0, fromIdx)
                let commaIdx = deltaSpan.IndexOf(',')
                let dx = Int32.Parse(deltaSpan.Slice(0, commaIdx))
                let dy = Int32.Parse(deltaSpan.Slice(commaIdx + 1))
                let location = span.Slice(fromIdx + " from ".Length).ToString()
                From(location, (dx, dy))

    location, instruction

check ("A", At(10606, 13707)) (parseInstruction "A is at 10606,13707")
check ("B", From("A", (17, -161))) (parseInstruction "B is +17,-161 from A")
check ("SHOVEL", (Between("F", "C"))) (parseInstruction "SHOVEL is between F and C")

let parseInstructions (lines: seq<string>) : list<string * Instruction> =
    lines |> Seq.map parseInstruction |> Seq.toList

let eval startLocation (instructions: Map<string, Instruction>) : int * int =
    let rec loop i =
        match i with
        | Between(l1, l2) ->
            let x1, y1 = loop (Map.find l1 instructions)
            let x2, y2 = loop (Map.find l2 instructions)
            (x1 + x2) / 2, (y1 + y2) / 2
        | From(l, (dx, dy)) ->
            let x, y = loop (Map.find l instructions)
            x + dx, y + dy
        | At(x, y) -> x, y

    let start = Map.find startLocation instructions
    loop start

let namesOn (l, i) =
    match i with
    | At _ -> [ l ]
    | From(lo, _) -> [ l; lo ]
    | Between(l1, l2) -> [ l; l1; l2 ]

let collect target (instructions: (string * Instruction) list) =
    let graph =
        instructions
        |> List.collect (fun ins ->
            let names = namesOn ins
            names |> List.map (fun n -> n, names))
        |> List.groupBy fst
        |> List.map (fun (n, pairs) -> n, pairs |> List.collect snd |> set)
        |> Map.ofList

    let rec visit visited name =
        if Set.contains name visited then
            visited
        else
            graph[name] |> Set.fold visit (Set.add name visited)

    visit Set.empty target

let partOne instructions = eval "SHOVEL" instructions

let partTwo instructions = eval "X" instructions

let sample =
    "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"
        .Split("\n")

parseInstructions sample |> Map.ofList |> eval "SHOVEL"

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day07.txt"))
    |> parseInstructions

partOne (Map.ofList input)

collect "X" input |> _.Count

let tryFindLocation target instructions =
    instructions
    |> Map.filter (fun k i ->
        k = target
        || match i with
           | Between(l1, l2) -> l1 = target || l2 = target
           | From(l, _) -> l = target
           | At _ -> false)

tryFindLocation "X" input
tryFindLocation "BFD" input
tryFindLocation "PGDNWP" input
tryFindLocation "HNWMTF" input
tryFindLocation "WMPV" input
