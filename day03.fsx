open System.IO

let parseTrees (lines: seq<string>) : Set<int * int> =
    seq {
        for y, line in Seq.indexed lines do
            for x, c in Seq.indexed line do
                if c = '#' then yield x, y
    }
    |> Set.ofSeq

let isSquare (ax, ay) (bx, by) (trees: Set<int * int>) =
    let dx, dy = bx - ax, by - ay

    Set.contains (ax - dy, ay + dx) trees
    && Set.contains (bx - dy, by + dx) trees

let countSquares
    (isEdge: int * int -> bool)
    (candidatesFor: int * int -> seq<int * int>)
    (trees: Set<int * int>)
    : int =
    trees
    |> Seq.collect (fun a -> candidatesFor a |> Seq.map (fun b -> a, b))
    |> Seq.filter (fun (ax, ay as a, (bx, by as b)) -> isEdge (bx - ax, by - ay) && isSquare a b trees)
    |> Seq.length

let partOne (trees: Set<int * int>) =
    let rows = trees |> Seq.groupBy snd |> Map.ofSeq
    countSquares (fun (dx, dy) -> dy = 0 && dx > 0) (fun (_, y) -> rows[y]) trees

let partTwo (trees: Set<int * int>) =
    countSquares (fun (dx, dy) -> dx > 0 && dy >= 0) (fun _ -> trees) trees

let trees =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day03.txt"))
    |> parseTrees

partOne trees

partTwo trees
