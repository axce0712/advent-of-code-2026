open System

let generatePassword start length seed =
    let max = start + length - 1

    let rec loop (idx, n) (value: string) =
        if value.Length >= max then
            value[start - 1 .. start - 1 + length - 1]
        else
            let letters = value[idx .. idx + n - 1].ToCharArray()
            let newValue = value + (Array.rev letters |> String)
            loop (idx + 1, n + 1) newValue

    loop (0, 1) seed

generatePassword 60 8 "abcde"

generatePassword 1672 16 "rdjqmwtp"

let L (seedLen: int64) (n: int64) = seedLen + n * (n + 1L) / 2L

let findN (seedLen: int64) (p: int64) =
    let rec grow hi =
        if L seedLen hi > p then hi else grow (hi * 2L)

    let rec search lo hi =
        if hi - lo = 1L then
            lo
        else
            let mid = lo + (hi - lo) / 2L

            if L seedLen mid <= p then search mid hi else search lo mid

    search 0L (grow 1L)

findN 5L (60L - 1L)

let rec findIdx (seedLen: int64) (p: int64) =
    let n = findN seedLen p
    let offset = p - L seedLen n
    let prevP = 2L * n - offset

    if prevP < seedLen then prevP else findIdx seedLen prevP

let generatePassword2 seed start length =
    [|
        for i in start .. 1L .. (start + length - 1L) do
            let idx = findIdx (String.length seed) (i - 1L)
            yield seed[int idx]
    |]
    |> String

generatePassword2 "abcde" 100_000_000_000_060L 8

generatePassword2 "rdjqmwtp" 100_000_000_001_672L 16
