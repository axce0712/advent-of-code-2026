open System
open System.Collections.Generic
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

let normalize (instructions: seq<int * Set<int>>) : Map<int, Set<int>> =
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
    (parseLine "5-7,6,2" |> Seq.singleton |> normalize)

let toArray (shape: Map<int, Set<int>>) : (Map<int, int> * int[][]) =
    let idMapping = shape.Keys |> Seq.sort |> Seq.mapi (fun i x -> x, i) |> Map.ofSeq

    let arr = Array.zeroCreate<int[]> idMapping.Count

    for id, idx in Map.toSeq idMapping do
        arr[idx] <- shape[id] |> Seq.map (fun n -> idMapping[n]) |> Seq.toArray

    idMapping, arr

let count (lookup: int[][]) (idx: int) : int =
    let dist = Array.create lookup.Length -1
    dist[idx] <- 0
    let queue = Queue [ idx ]
    let mutable last = idx

    while queue.Count > 0 do
        let x = queue.Dequeue()
        last <- x

        for y in lookup[x] do
            if dist[y] < 0 then
                dist[y] <- dist[x] + 1
                queue.Enqueue y

    dist[last]

let findMiddle (shape: Map<int, Set<int>>) : int =
    let idMapping, arr = toArray shape

    idMapping |> Map.toSeq |> Seq.minBy (fun (_, idx) -> count arr idx) |> fst

let instructionManual =
    "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

let sample = instructionManual |> _.Split('\n') |> parse |> normalize

let arr = toArray sample

findMiddle sample

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day06.txt"))

let shape = input |> parse |> normalize

findMiddle shape
