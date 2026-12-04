open System
open System.IO

let doesInstructionFit (index: int) (size: int) (input: string) : bool =
    let rec loop i =
        if i >= input.Length then
            true
        else if input[i] = '?' || input[i] = input[index] then
            loop (i + size)
        else
            false

    let start = index % size
    loop start

let shortestSequenceOfInstructions (input: string) : int =
    let rec loop firstIndex size (index: int) =
        if doesInstructionFit index size input then
            let span = input.AsSpan().Slice(index + 1)
            let nextIndex = span.IndexOfAnyExcept('?')

            if nextIndex = -1 then
                size
            else
                loop firstIndex size (index + 1 + nextIndex)
        else
            loop firstIndex (size + 1) firstIndex

    let span = input.AsSpan()
    let firstIndex = span.IndexOfAnyExcept('?')

    if firstIndex = -1 then
        1
    else
        loop firstIndex 1 firstIndex

let partOne barcodes =
    barcodes
    |> Array.sumBy shortestSequenceOfInstructions

let partTwo barcodes =
    barcodes
    |> String.concat ""
    |> shortestSequenceOfInstructions

let barcodes =
    File.ReadAllLines(Path.Combine(__SOURCE_DIRECTORY__, "inputs", "day04.txt"))

partOne barcodes

partTwo barcodes
