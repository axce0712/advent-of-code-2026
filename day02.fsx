open System.IO

let pattern = "roygbv"
let n = pattern.Length

let indexOf (c: char) : int = pattern.IndexOf(c)

let distance (pos: int) (target: int) : int = (target - pos + n - 1) % n + 1

let travel (program: string) : int =
    program
    |> Seq.map indexOf
    |> Seq.append [ 0 ]
    |> Seq.pairwise
    |> Seq.sumBy (fun (pos, target) -> distance pos target)

let travelFurthest (program: string) : int =
    let decrement key =
        Map.change key (function
            | Some 1
            | None -> None
            | Some count -> Some(count - 1))

    let rec loop pos remaining total =
        let furthest =
            [ n .. -1 .. 1 ]
            |> List.tryFind (fun d -> remaining |> Map.containsKey ((pos + d) % n))

        match furthest with
        | None -> total
        | Some d ->
            let next = (pos + d) % n
            loop next (decrement next remaining) (total + d)

    let counts = program |> Seq.countBy indexOf |> Map.ofSeq
    loop 0 counts 0

let input =
    File.ReadAllText(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day02.txt"))

// [ "obbvb"; "roygbv"; "vbgyor"; "vvvvvv" ] |> List.iter (travel >> printfn "%d")
travel input |> printfn "%d"

// [ "rybryb"; "vrvbvg"; "groovyyoyo"; "roygbvroygbvroygbv" ] |> List.iter (travelFurthest >> printfn "%d")
travelFurthest input |> printfn "%d"