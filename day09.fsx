open System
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

// let sample1 =
//     "...#..
// ......
// F...F.
// L..7..
// ......
// ...#.."
//         .Split('\n', StringSplitOptions.RemoveEmptyEntries)

// array2D sample1 |> deduceShape |> print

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

let input =
    File.ReadLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day09.txt"))
    |> array2D

partOne input
