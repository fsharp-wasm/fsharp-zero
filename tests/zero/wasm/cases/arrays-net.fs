// the static methods of System.Array, a queue with a capacity and value options
open System
open System.Collections.Generic

[<EntryPoint>]
let main _ =
    let source = [| 1 .. 8 |]
    let target = Array.zeroCreate<int> 8
    Array.Copy(source, target, 5)
    printfn "%A" target
    Array.Copy(source, 2, target, 4, 3)
    printfn "%A" target
    Array.Copy(target, 0, target, 2, 6)
    printfn "%A" target
    Array.Clear(target, 1, 3)
    let words = [| "a"; "b"; "c" |]
    Array.Clear(words, 0, 2)
    printfn "%A %b" target (isNull words.[0])

    let queue = Queue<int>(2)

    for i in source do
        queue.Enqueue i

    printfn "%d %d %d" queue.Count (queue.Dequeue()) (queue.Peek())

    let list = ResizeArray [ 0 ]
    list.AddRange [| 1; 2 |]
    list.AddRange(seq { 3..4 })
    printfn "%A %d" (List.ofSeq list) list.Count

    for x in [ 1.0f; nanf; infinityf; -infinityf ] do
        printf
            "%b %b %b %b %b; "
            (Single.IsNaN x)
            (Single.IsInfinity x)
            (Single.IsFinite x)
            (Single.IsPositiveInfinity x)
            (Single.IsNegativeInfinity x)

    printfn ""
    let some = ValueSome 3
    let none: int voption = ValueNone
    printfn "%b %b %d %b" some.IsSome none.IsSome some.Value none.IsNone
    printfn "%A %A %b" (ValueOption.toOption some) (ValueOption.toOption none) (ValueOption.ofOption (Some 1) = ValueSome 1)
    0
