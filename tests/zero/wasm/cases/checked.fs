// `open Checked`, and the sums of FSharp.Core, which check for overflow too
open System

let attempt name (compute: unit -> 'a) =
    try
        printfn "%s %A" name (compute ())
    with :? OverflowException as error ->
        printfn "%s %s" name error.Message

let sums () =
    attempt "list" (fun () -> List.sum [ Int32.MaxValue; 1 ])
    attempt "array" (fun () -> Array.sumBy int64 [| 1; 2 |])
    attempt "seq" (fun () -> Seq.sumBy (fun x -> x * 1) (seq { Int32.MinValue; -1 }))
    attempt "floats" (fun () -> List.sum [ 1e308; 1e308 ])
    printfn "%d" (Int32.MaxValue + 1)

open Checked

[<EntryPoint>]
let main _ =
    sums ()
    let big, small = Int32.MaxValue, Int32.MinValue
    attempt "add" (fun () -> big + 1)
    attempt "add ok" (fun () -> big + -1)
    attempt "sub" (fun () -> small - 1)
    attempt "mul" (fun () -> big * 2)
    attempt "neg" (fun () -> -small)
    attempt "long" (fun () -> Int64.MaxValue + 1L)
    attempt "long sub" (fun () -> Int64.MinValue - 1L)
    attempt "long mul" (fun () -> Int64.MinValue * -1L)
    attempt "long mul ok" (fun () -> 3037000499L * 3037000499L)
    attempt "uint" (fun () -> 0u - 1u)
    attempt "uint mul" (fun () -> 65536u * 65536u)
    attempt "ulong" (fun () -> UInt64.MaxValue + 1UL)
    attempt "ulong mul" (fun () -> 4294967296UL * 4294967296UL)
    attempt "byte add" (fun () -> 200uy + 100uy)
    attempt "sbyte" (fun () -> -100y - 100y)

    attempt "byte 300" (fun () -> byte 300)
    attempt "byte -1" (fun () -> byte -1)
    attempt "sbyte 127" (fun () -> sbyte 127L)
    attempt "int of long" (fun () -> int 3000000000L)
    attempt "int of ulong" (fun () -> int UInt64.MaxValue)
    attempt "uint32 -1" (fun () -> uint32 -1)
    attempt "uint64 -1" (fun () -> uint64 -1)
    attempt "int64 of ulong" (fun () -> int64 UInt64.MaxValue)
    attempt "char" (fun () -> char 65)
    attempt "int of float" (fun () -> int 3e9)
    attempt "int of nan" (fun () -> int nan)
    attempt "int of -2147483648.9" (fun () -> int -2147483648.9)
    attempt "byte of 255.9" (fun () -> byte 255.9)
    attempt "long of 1e19" (fun () -> int64 1e19)
    attempt "long of min" (fun () -> int64 -9223372036854775808.0)
    attempt "float" (fun () -> float big + 1.0)
    0
