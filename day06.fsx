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

let count (lookup: int[][]) (idx: int) =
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

    dist

let partOne (shape: Map<int, Set<int>>) : int =
    let idMapping, arr = toArray shape

    idMapping
    |> Map.toSeq
    |> Seq.minBy (fun (_, idx) -> count arr idx |> Array.max)
    |> fst

let instructionManual =
    "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"

let sample = instructionManual |> _.Split('\n') |> parse |> normalize

let mapping, arr = toArray sample

let distance (x1, y1) (x2, y2) = abs (x1 - x2) + abs (y1 - y2)

check 3 (distance (11, 20) (10, 22))
check 1 (distance (11, 20) (12, 20))

let diamond (x, y) d =
    seq {
        for dx in -d .. d do
            let dy = d - abs dx
            yield (x + dx, y + dy)
            yield (x + dx, y - dy)
    }
    |> Seq.distinct

let locate (a, dA) (b, dB) (c, dC) =
    diamond a dA
    |> Seq.filter (fun p -> distance p b = dB)
    |> Seq.filter (fun p -> distance p c = dC)
    |> Seq.exactlyOne

check (12, 22) (locate ((11, 20), 3) ((10, 22), 2) ((12, 20), 2))

let partTwo (id1, a) (id2, b) (id3, c) (targetId: int) (shape: Map<int, Set<int>>) : int * int =
    let mapping, arr = toArray shape

    let dA = count arr (mapping[id1]) |> Array.item mapping[targetId]
    let dB = count arr (mapping[id2]) |> Array.item mapping[targetId]
    let dC = count arr (mapping[id3]) |> Array.item mapping[targetId]

    locate (a, dA) (b, dB) (c, dC)

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day06.txt"))

let shape = input |> parse |> normalize

partOne shape

partTwo (1, (47, 30)) (2, (29, 59)) (3, (56, 35)) 2026 shape
