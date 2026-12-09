open System
open System.IO

let check expected actual =
    if actual <> expected then
        failwithf "Expected %A but got %A" expected actual

type Instruction =
    | At of x: int * y: int
    | From of location: string * d: (int * int)
    | Between of location1: string * location2: string

let parseInstruction (line: string) : string * Instruction =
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
check ("SHOVEL", Between("F", "C")) (parseInstruction "SHOVEL is between F and C")

let parseInstructions (lines: seq<string>) : Map<string, Set<Instruction>> =
    lines
    |> Seq.map parseInstruction
    |> Seq.groupBy fst
    |> Seq.map (fun (l, is) -> l, is |> Seq.map snd |> Set.ofSeq)
    |> Map.ofSeq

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

parseInstructions sample

let tryEvaluate startLocation (instructions: Map<string, Set<Instruction>>) : (int * int) option =
    let rec resolve visiting name =
        if Set.contains name visiting then
            None
        else
            match Map.tryFind name instructions with
            | None -> None
            | Some defs -> defs |> Seq.tryPick (evalInstruction (Set.add name visiting))

    and evalInstruction visiting i =
        match i with
        | At(x, y) -> Some(x, y)
        | From(l, (dx, dy)) -> resolve visiting l |> Option.map (fun (x, y) -> x + dx, y + dy)
        | Between(l1, l2) ->
            match resolve visiting l1, resolve visiting l2 with
            | Some(x1, y1), Some(x2, y2) -> Some((x1 + x2) / 2, (y1 + y2) / 2)
            | _ -> None

    resolve Set.empty startLocation

type Equation =
    { Terms: Map<string, float>
      X: float
      Y: float }

let toEquation (l: string) (i: Instruction) : Equation =
    match i with
    | At(x, y) ->
        { Terms = Map.ofList [ l, 1 ]
          X = x
          Y = y }
    | From(lo, (dx, dy)) ->
        { Terms = Map.ofList [ (l, 1); (lo, -1) ]
          X = dx
          Y = dy }
    | Between(l1, l2) ->
        { Terms = Map.ofList [ (l1, 1); (l2, 1); (l, -2) ]
          X = 0
          Y = 0 }

check
    { Terms = Map.ofList [ "A", 1 ]
      X = 10606
      Y = 13707 }
    (toEquation "A" (At(10606, 13707)))

check
    { Terms = Map.ofList [ ("A", 1); ("B", -1) ]
      X = 17
      Y = -161 }
    (toEquation "A" (From("B", (17, -161))))

check
    { Terms = Map.ofList [ ("F", 1); ("C", 1); ("SHOVEL", -2) ]
      X = 0
      Y = 0 }
    (toEquation "SHOVEL" (Between("F", "C")))

let tryEval (equation: Equation) : Option<float * float> =
    let nonZeroTerms = equation.Terms |> Map.filter (fun _ v -> v <> 0.0)
    
    match Map.count nonZeroTerms with
    | 1 ->
        match nonZeroTerms |> Seq.head |> _.Value with
        | 1.0 -> Some(equation.X, equation.Y)
        | n -> Some(equation.X / n, equation.Y / n)
    | _ -> None

check (Some (2.0, 2.0)) (tryEval { Terms = Map.ofList [ ("A", 1) ]; X = 2; Y = 2 })
check (Some (2.0, 2.0)) (tryEval { Terms = Map.ofList [ ("A", 2) ]; X = 4; Y = 4 })
check None (tryEval { Terms = Map.ofList [ ("A", 1); ("B", -1) ]; X = 4; Y = 4 })

let scale (k: float) (eq : Equation) : Equation =
    { Terms = eq.Terms |> Map.map (fun _ v -> v * k) |> Map.filter (fun _ v -> v <> 0.0)
      X = eq.X * k
      Y = eq.Y * k }

check
    { Terms = Map.ofList [ ("F", 2); ("C", 2); ("SHOVEL", -4) ]
      X = 0
      Y = 0 }
    (toEquation "SHOVEL" (Between("F", "C")) |> scale 2)
    
check
    { Terms = Map.ofList [ ("A", 2); ("B", -2) ]
      X = 34
      Y = -322 }
    (toEquation "A" (From("B", (17, -161))) |> scale 2)

let calcPivot l equation =
    let coefficient = equation.Terms |> Map.find l
    scale (1.0 / coefficient) equation
    
check
    { Terms = Map.ofList [("D", 1.0); ("B", -0.5); ("E", -0.5)]
      X = 0
      Y = 0 }
    (toEquation "D" (Between("E", "B")) |> calcPivot "D")

parseInstructions sample |> Map.fold (fun acc l i -> i |> Set.map (toEquation l) |> Set.union acc) Set.empty

parseInstructions sample |> tryEvaluate "SHOVEL"

let partOne instructions = tryEvaluate "SHOVEL" instructions

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day07.txt"))
    |> parseInstructions

partOne input

let collect target (instructions: Map<string, Set<Instruction>>) =
    let namesOn name instruction =
        match instruction with
        | At _ -> [ name ]
        | From(l, _) -> [ name; l ]
        | Between(l1, l2) -> [ name; l1; l2 ]

    let graph =
        [ for KeyValue(name, defs) in instructions do
              for instruction in defs do
                  let names = namesOn name instruction

                  for n in names do
                      yield n, names ]
        |> List.groupBy fst
        |> List.map (fun (n, pairs) -> n, pairs |> List.collect snd |> set)
        |> Map.ofList

    let rec visit visited name =
        if Set.contains name visited then
            visited
        else
            graph[name] |> Set.fold visit (Set.add name visited)

    visit Set.empty target

collect "X" input |> Set.count
