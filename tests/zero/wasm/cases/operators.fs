/// list append, byte literals, ranges with a computed step, bit counting, reference equality
module OperatorsCase

open System.Numerics

type R = { A: int }

[<EntryPoint>]
let main argv =
    let l = [ 1; 2 ] @ [ 3 ] @ [] @ [ 4 ]
    printfn "%A" l
    let bytes = "hello"B
    printfn "%A %d %d" bytes bytes.Length (Array.sumBy int bytes)

    let step = argv.Length + 3

    for i in 0 .. step .. 20 do
        printf "%d " i

    for i in 10 .. -step .. 0 do
        printf "%d " i

    printfn ""

    try
        for i in 1 .. argv.Length .. 3 do
            printfn "%d" i
    with e ->
        printfn "zero step"

    for x in [ 0; 1; 7; 1024; -1 ] do
        printfn
            "%d %d %d"
            (BitOperations.LeadingZeroCount(uint32 x))
            (BitOperations.TrailingZeroCount x)
            (BitOperations.PopCount(uint32 x))

    printfn "%d %d" (BitOperations.LeadingZeroCount 1UL) (BitOperations.PopCount 0xFFFFFFFFFFUL)
    let r = { A = 1 }
    let s = r
    printfn "%b %b %b" (obj.ReferenceEquals(r, s)) (obj.ReferenceEquals(r, { A = 1 })) (r = { A = 1 })
    0
