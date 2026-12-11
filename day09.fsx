open System

let input =
    "...#..
......
F...F.
L..7..
......
...#.."

let height = input.Split('\n', StringSplitOptions.RemoveEmptyEntries).Length

let lineOffset = input.Length / height

let width = lineOffset - Environment.NewLine.Length

let get (x, y) (arr: char[,]) =
    if x < 0 || x >= Array2D.length2 arr || y < 0 || y >= Array2D.length1 arr then
        '#'
    else
        Array2D.get arr y x

let (|OneOf|_|) (targets: 'a list) (c: 'a) =
    if List.contains c targets then Some() else None

let getShape (x, y) arr =
    let tile = get (x, y) arr

    if tile = '.' then
        let left = get (x - 1, y) arr
        let top = get (x, y - 1) arr
        let right = get (x + 1, y) arr
        let bottom = get (x, y + 1) arr

        match left, top, right, bottom with
        | OneOf ['#'; '7'; 'J']     , OneOf ['#'; 'J'; 'L']     , OneOf ['.'; '-'; '7'; 'J'], OneOf ['.'; '|'; 'J'; 'L'] -> 'F'
        | OneOf ['.'; '-'; 'F'; 'L'], OneOf ['#'; 'J'; 'L']     , OneOf ['.'; '#'; 'F'; 'L'], OneOf ['|'; 'J'; 'L'] -> '7'
        | OneOf ['.'; '-'; 'L'; 'F'], OneOf ['.'; '|'; '7'; 'F'], OneOf ['#'; 'F'; 'L']     , OneOf ['#'; 'F'; '7']      -> 'J'
        | OneOf ['#'; '7'; 'J'; '|'], OneOf ['.'; '|'; '7'; 'F'], OneOf ['.'; '-'; '7'; 'J'], OneOf ['#'; '7'; 'F'; '-'] -> 'L'
        | OneOf [ 'F'; 'L'; '-' ]   , _                         , OneOf [ '7'; 'J'; '-' ]   , _                          -> '-'
        | _                         , OneOf [ '7'; 'F'; '|' ], _                            , OneOf [ 'J'; 'L'; '|' ]    -> '|'
        | _ -> tile
    else
        tile


let deduceShape arr =
    let mutable changed = true
    let copy = Array2D.copy arr

    while changed do
        changed <- false

        for y in 0..1 .. Array2D.length1 copy - 1 do
            for x in 0..1 .. Array2D.length2 copy - 1 do
                let newTile = getShape (x, y) copy

                if newTile <> get (x, y) copy then
                    Array2D.set copy y x newTile
                    changed <- true

    copy

let print (arr: char[,]) =
    for y in 0..1 .. Array2D.length1 arr - 1 do
        for x in 0..1 .. Array2D.length2 arr - 1 do
            printf "%c" (Array2D.get arr y x)

        printfn ""

let arr = input.Split('\n', StringSplitOptions.RemoveEmptyEntries) |> array2D

deduceShape arr |> print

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
|> array2D
|> deduceShape
|> print