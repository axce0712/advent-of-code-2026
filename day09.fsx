open System
open System.Collections.Generic
open System.IO

let get (x, y) (arr: char[,]) =
    if x < 0 || x >= Array2D.length2 arr || y < 0 || y >= Array2D.length1 arr then
        '#'
    else
        Array2D.get arr y x

type Side =
    | Connects
    | Blocked
    | Unknown

type Direction =
    | Left
    | Top
    | Right
    | Bottom

let side (pointingAtMe: list<char>) neighbour =
    if neighbour = '.' then Unknown
    elif List.contains neighbour pointingAtMe then Connects
    else Blocked

let shapeOf dirs =
    match dirs with
    | [ Top; Bottom ] -> Some '|'
    | [ Left; Right ] -> Some '-'
    | [ Top; Right ] -> Some 'L'
    | [ Left; Top ] -> Some 'J'
    | [ Left; Bottom ] -> Some '7'
    | [ Right; Bottom ] -> Some 'F'
    | _ -> None

let rec pairs list =
    match list with
    | [] -> []
    | x :: rest -> [ for y in rest -> [ x; y ] ] @ pairs rest

let candidates (x, y) arr =
    let sides =
        [
            Left, side [ '-'; 'F'; 'L' ] (get (x - 1, y) arr)
            Top, side [ '|'; '7'; 'F' ] (get (x, y - 1) arr)
            Right, side [ '-'; '7'; 'J' ] (get (x + 1, y) arr)
            Bottom, side [ '|'; 'J'; 'L' ] (get (x, y + 1) arr)
        ]

    let connected = sides |> List.filter (fun (_, s) -> s = Connects) |> List.map fst
    let possible = sides |> List.filter (fun (_, s) -> s <> Blocked) |> List.map fst

    pairs possible
    |> List.filter (fun pair -> connected |> List.forall (fun c -> List.contains c pair))
    |> List.choose shapeOf

let getShape (x, y) arr =
    match candidates (x, y) arr with
    | [ shape ] -> Some shape
    | _ -> None

let print (arr: char[,]) =
    for y in 0..1 .. Array2D.length1 arr - 1 do
        for x in 0..1 .. Array2D.length2 arr - 1 do
            printf "%c" (Array2D.get arr y x)

        printfn ""

let deduceShape arr =
    let mutable changed = true
    let copy = Array2D.copy arr

    while changed do
        changed <- false

        for y in 0..1 .. Array2D.length1 copy - 1 do
            for x in 0..1 .. Array2D.length2 copy - 1 do
                if copy[y, x] = '.' then
                    match getShape (x, y) copy with
                    | Some t ->
                        copy[y, x] <- t
                        changed <- true
                    | None -> ()

    copy

let basePrintTime =
    function
    | '|' -> 2
    | '-' -> 3
    | 'F' -> 5
    | '7' -> 7
    | 'L' -> 11
    | 'J' -> 13
    | _ -> 0

let count (arr: char[,]) : int64 =
    let mutable acc = 0L

    for y in 0..1 .. Array2D.length1 arr - 1 do
        for x in 0..1 .. Array2D.length2 arr - 1 do
            let printTime = Array2D.get arr y x |> basePrintTime |> int64
            acc <- acc + printTime * (1L + int64 (y + 1000 * x))

    acc

let partOne = deduceShape >> count

let dirsOf =
    function
    | '|' -> [ Top; Bottom ]
    | '-' -> [ Left; Right ]
    | 'L' -> [ Top; Right ]
    | 'J' -> [ Left; Top ]
    | '7' -> [ Left; Bottom ]
    | 'F' -> [ Right; Bottom ]
    | _ -> []

let move (x, y) =
    function
    | Left -> (x - 1, y)
    | Top -> (x, y - 1)
    | Right -> (x + 1, y)
    | Bottom -> (x, y + 1)

let opposite =
    function
    | Left -> Right
    | Right -> Left
    | Top -> Bottom
    | Bottom -> Top

type Chain =
    | Closed of length: int
    | Open

let followChain start (arr: char[,]) =
    let rec walk pos going steps =
        let next = move pos going

        if next = start then
            Closed(steps + 1)
        else
            match dirsOf (get next arr) |> List.filter (fun d -> d <> opposite going) with
            | [ d ] -> walk next d (steps + 1)
            | _ -> Open

    match dirsOf (get start arr) with
    | [ first; _ ] -> walk start first 0
    | _ -> Open

let neighbours (x, y) =
    seq {
        x - 1, y
        x + 1, y
        x, y - 1
        x, y + 1
    }

let solve (input: char[,]) =
    let arr = deduceShape input
    let undo = Stack<int * int>()

    let cells =
        [
            for y in 0 .. Array2D.length1 arr - 1 do
                for x in 0 .. Array2D.length2 arr - 1 do
                    (x, y)
        ]

    let total = cells |> List.filter (fun p -> get p arr <> '#') |> List.length

    let place (x, y) t =
        arr[y, x] <- t
        undo.Push((x, y))

    let undoTo mark =
        while undo.Count > mark do
            let (x, y) = undo.Pop()
            arr[y, x] <- '.'

    let closesSmallLoop (x, y) t =
        if dirsOf t |> List.exists (fun d -> get (move (x, y) d) arr = '.') then
            false
        else
            arr[y, x] <- t
            let result = followChain (x, y) arr
            arr[y, x] <- '.'

            match result with
            | Closed n -> n < total
            | Open -> false

    let safeCandidates p =
        candidates p arr |> List.filter (fun t -> not (closesSmallLoop p t))

    let propagate (x, y) =
        let todo = Queue<int * int>(neighbours (x, y))
        let mutable ok = true

        while ok && todo.Count > 0 do
            let p = todo.Dequeue()

            if get p arr = '.' then
                match safeCandidates p with
                | [] -> ok <- false
                | [ t ] ->
                    place p t
                    neighbours p |> Seq.iter todo.Enqueue
                | _ -> ()

        ok

    let rec search () =
        let best =
            let options =
                cells
                |> Seq.filter (fun p -> get p arr = '.')
                |> Seq.map (fun p -> p, safeCandidates p)
                |> Seq.cache

            match options |> Seq.tryFind (fun (_, o) -> o.Length <= 2) with
            | Some b -> Some b
            | None -> options |> Seq.sortBy (fun (_, o) -> o.Length) |> Seq.tryHead

        match best with
        | None ->
            let firstTile = cells |> List.find (fun p -> get p arr <> '#')
            followChain firstTile arr = Closed total
        | Some(target, options) ->
            options
            |> List.exists (fun t ->
                let mark = undo.Count
                place target t

                if propagate target && search () then
                    true
                else
                    undoTo mark
                    false)

    if search () then Some arr else None

let partTwo input =
    match solve input with
    | Some board -> count board
    | None -> failwith "no solution"

let sample1 =
    "...#..
......
F...F.
L..7..
......
...#.."
        .Split('\n', StringSplitOptions.RemoveEmptyEntries)

let sample2 =
    "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
.........."
        .Split('\n', StringSplitOptions.RemoveEmptyEntries)

array2D sample2 |> deduceShape |> count

array2D sample2 |> solve |> Option.get |> print


let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day09.txt"))
    |> array2D

partOne input

partTwo input
