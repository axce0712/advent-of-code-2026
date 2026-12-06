open System
open System.IO

let check expected actual =
    if actual <> expected then
        failwithf "Expected %A but got %A" expected actual

let slice (range: Range) (span: ReadOnlySpan<_>) : ReadOnlySpan<_> =
    let struct (offset, length) = range.GetOffsetAndLength(span.Length)
    span.Slice(offset, length)

let parseLine (line: string) : int * Set<int> =
    let span = line.AsSpan()
    let mutable enumerator = span.Split('-')

    enumerator.MoveNext() |> ignore
    let id = Int32.Parse(slice enumerator.Current span)

    enumerator.MoveNext() |> ignore
    let otherLightsSpan = slice enumerator.Current span

    enumerator <- otherLightsSpan.Split(',')
    let mutable connectedTo = []

    while enumerator.MoveNext() do
        connectedTo <- Int32.Parse(slice enumerator.Current otherLightsSpan) :: connectedTo

    id, set connectedTo

let parse (lines: seq<string>) : seq<int * Set<int>> = Seq.map parseLine lines

check (5, set [ 7; 6; 2 ]) (parseLine "5-7,6,2")

let unfold (instructions: seq<int * Set<int>>) : Map<int, Set<int>> =
    (Map.empty, instructions)
    ||> Seq.fold (fun acc (id, xs) ->
        let newAcc =
            acc
            |> Map.change id (function
                | None -> Some xs
                | Some ys -> Some(Set.union xs ys))

        (newAcc, xs)
        ||> Set.fold (fun acc x ->
            acc
            |> Map.change x (function
                | None -> Some(set [ id ])
                | Some ys -> Set.add id ys |> Some)))

check
    (Map.ofList
        [
            5, set [ 7; 6; 2 ]
            7, set [ 5 ]
            6, set [ 5 ]
            2, set [ 5 ]

        ])
    (parseLine "5-7,6,2" |> Seq.singleton |> unfold)

let count (shape: Map<int, Set<int>>) (id: int) : int =
    let rec loop acc visited candidates =
        let next = candidates |> Seq.map (fun x -> Map.find x shape) |> Seq.reduce Set.union

        let newCandidates = Set.difference next visited

        if Set.isEmpty newCandidates then
            acc
        else
            loop (acc + 1) (Set.union visited newCandidates) newCandidates

    let start = Map.find id shape

    loop 1 start start

let findMiddle (shape: Map<int, Set<int>>) : int =
    shape |> Map.keys |> Seq.minBy (count shape)

let instructionManual =
    "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

let sample = instructionManual |> _.Split('\n') |> parse |> unfold

check 2 (count sample 6)
check 3 (count sample 1)
check 4 (count sample 4)

findMiddle sample

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day06.txt"))

let shape = input |> parse |> unfold

findMiddle shape
