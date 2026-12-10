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
    {
        Terms: Map<string, decimal>
        X: decimal
        Y: decimal
    }

let toEquation (l: string) (i: Instruction) : Equation =
    match i with
    | At(x, y) ->
        {
            Terms = Map.ofList [ (l, 1m) ]
            X = decimal x
            Y = decimal y
        }
    | From(lo, (dx, dy)) ->
        {
            Terms = Map.ofList [ (l, 1m); (lo, -1m) ]
            X = decimal dx
            Y = decimal dy
        }
    | Between(l1, l2) ->
        {
            Terms = Map.ofList [ (l1, 1m); (l2, 1m); (l, -2m) ]
            X = 0m
            Y = 0m
        }

check
    {
        Terms = Map.ofList [ ("A", 1m) ]
        X = 10606m
        Y = 13707m
    }
    (toEquation "A" (At(10606, 13707)))

check
    {
        Terms = Map.ofList [ ("A", 1m); ("B", -1m) ]
        X = 17m
        Y = -161m
    }
    (toEquation "A" (From("B", (17, -161))))

check
    {
        Terms = Map.ofList [ ("F", 1m); ("C", 1m); ("SHOVEL", -2m) ]
        X = 0m
        Y = 0m
    }
    (toEquation "SHOVEL" (Between("F", "C")))

let scale (k: decimal) (eq: Equation) : Equation =
    {
        Terms = eq.Terms |> Map.map (fun _ v -> v * k) |> Map.filter (fun _ v -> v <> 0m)
        X = eq.X * k
        Y = eq.Y * k
    }

check
    {
        Terms = Map.ofList [ ("F", 2m); ("C", 2m); ("SHOVEL", -4m) ]
        X = 0m
        Y = 0m
    }
    (toEquation "SHOVEL" (Between("F", "C")) |> scale 2m)

check
    {
        Terms = Map.ofList [ ("A", 2m); ("B", -2m) ]
        X = 34m
        Y = -322m
    }
    (toEquation "A" (From("B", (17, -161))) |> scale 2m)

let normalize l equation =
    let coefficient = equation.Terms |> Map.find l
    scale (1m / coefficient) equation

check
    {
        Terms = Map.ofList [ ("D", 1m); ("B", -0.5m); ("E", -0.5m) ]
        X = 0m
        Y = 0m
    }
    (toEquation "D" (Between("E", "B")) |> normalize "D")

parseInstructions sample
|> Map.fold (fun acc l i -> i |> Set.map (toEquation l) |> Set.union acc) Set.empty

let diff (eq1: Equation) (eq2: Equation) : Equation =
    let all = Set.union (Set.ofSeq eq1.Terms.Keys) (Set.ofSeq eq2.Terms.Keys)

    let newTerms =
        (Map.empty, all)
        ||> Set.fold (fun acc l ->
            match Map.tryFind l eq2.Terms, Map.tryFind l eq1.Terms with
            | Some c2, Some c1 when c2 - c1 = 0m -> acc
            | Some c2, Some c1 -> Map.add l (c2 - c1) acc
            | Some c2, None -> Map.add l c2 acc
            | None, Some c1 -> Map.add l (-c1) acc
            | None, None -> failwith "At least one of the equations should have a coefficient")

    {
        Terms = newTerms
        X = eq2.X - eq1.X
        Y = eq2.Y - eq1.Y
    }

check
    {
        Terms = Map.ofList [ ("SHOVEL", -2m); ("F", 1m) ]
        X = 91m
        Y = -60m
    }
    (diff
        {
            Terms = Map.ofList [ ("C", 1m) ]
            X = -91m
            Y = 60m
        }
        {
            Terms = Map.ofList [ ("SHOVEL", -2m); ("C", 1m); ("F", 1m) ]
            X = 0m
            Y = 0m
        })

let subtract target (eq1: Equation) (eq2: Equation) : Equation =
    let eq2' = normalize target eq2
    let eq1' = normalize target eq1
    diff eq1' eq2'

check
    {
        Terms = Map.ofList [ ("F", 1m); ("SHOVEL", -2m) ]
        X = 91m
        Y = -60m
    }
    (subtract
        "C"
        {
            Terms = Map.ofList [ ("C", 1m) ]
            X = -91m
            Y = 60m
        }
        {
            Terms = Map.ofList [ ("SHOVEL", -2m); ("C", 1m); ("F", 1m) ]
            X = 0m
            Y = 0m
        })

let equations =
    parseInstructions sample
    |> Map.fold (fun acc l i -> i |> Set.map (toEquation l) |> Set.union acc) Set.empty

let start = Seq.find (fun eq -> eq.Terms |> Map.containsKey "SHOVEL") equations

let solve target (instructions: Map<string, Set<Instruction>>) : decimal * decimal =
    let rec loop (eqs: Set<Equation>) (eq: Equation) =
        if Map.count eq.Terms = 1 then
            let normalized = normalize target eq
            normalized.X, normalized.Y
        else
            let next, nextEq =
                eq.Terms.Keys
                |> Seq.filter (fun e -> e <> target)
                |> Seq.collect (fun e ->
                    eqs
                    |> Seq.filter (fun eq -> eq.Terms |> Map.containsKey e)
                    |> Seq.map (fun eq -> e, eq))
                |> Seq.head

            let newEq = subtract next nextEq eq
            loop (Set.remove nextEq eqs) newEq

    let equations =
        instructions
        |> Map.fold (fun acc l i -> i |> Set.map (toEquation l) |> Set.union acc) Set.empty

    let start = Seq.find (fun eq -> eq.Terms |> Map.containsKey target) equations
    loop (Set.remove start equations) start

solve "SHOVEL" (parseInstructions sample)

parseInstructions sample |> solve "SHOVEL"

let partOne instructions = tryEvaluate "SHOVEL" instructions

let partTwo instructions = solve "X" instructions

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day07.txt"))
    |> parseInstructions

partOne input

partTwo input
