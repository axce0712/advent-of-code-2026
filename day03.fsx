open System.IO

let parseTrees (lines: seq<string>) : Set<int * int> =
    let tryParseTree y line =
        line
        |> Seq.indexed
        |> Seq.choose (fun (x, c) -> if c = '#' then Some(x, y) else None)

    lines
    |> Seq.indexed
    |> Seq.collect (fun (y, line) -> tryParseTree y line)
    |> Set.ofSeq

let isSquare (ax, ay) (bx, by) (trees: Set<int * int>) =
    let dx, dy = bx - ax, by - ay
    
    let mapping (x, y) (dx, dy) = (x + dx, y + dy), (x + dx, y + dy)
    
    let squarePositions =
        [ (dx, dy); (-dy, dx); (-dx, -dy); (dy, -dx) ]
        |> Seq.mapFold mapping (ax, ay)
        |> fst
        
    squarePositions |> Seq.forall (fun (x, y) -> Set.contains (x, y) trees)

let countSquares nextTreePredicate (trees: Set<int * int>) : int =
    let folder squaresSoFar (tx, ty) =
        let candidates =
            trees
            |> Set.filter (fun (x, y) -> nextTreePredicate (tx, ty) (x, y))
        
        let newSquares =
            candidates |> Seq.sumBy (fun (cx, cy) -> if isSquare (cx, cy) (tx, ty) trees then 1 else 0)
            
        squaresSoFar + newSquares
    
    trees       
    |> Set.fold folder 0

let partOne = countSquares (fun (ax, ay) (bx, by) -> ay = by && ax < bx)

let partTwo = countSquares (fun (ax, ay) (bx, by) -> ay <= by && ax < bx)

let trees =
    File.ReadLines (Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day03.txt"))
    |> parseTrees

partOne trees

partTwo trees
