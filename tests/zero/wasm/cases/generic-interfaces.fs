// a generic class behind a generic interface, and enumerating classes of the program

open System.Collections
open System.Collections.Generic

type ISource<'T> =
    abstract Get: unit -> 'T
    abstract Map: ('T -> 'U) -> 'U

type Holder<'T>(value: 'T) =
    interface ISource<'T> with
        member _.Get() = value
        member _.Map f = f value

type Tagged<'T>(items: 'T list) =
    interface IEnumerable<'T> with
        member _.GetEnumerator() : IEnumerator<'T> = (Seq.ofList items).GetEnumerator()

    interface IEnumerable with
        member _.GetEnumerator() : IEnumerator = (Seq.ofList items).GetEnumerator() :> IEnumerator

type Alias<'T> = Tagged<'T>

let describe (source: ISource<'T>) = sprintf "%A %s" (source.Get()) (source.Map(fun x -> string (box x)))

[<EntryPoint>]
let main _ =
    printfn "%s | %s" (describe (Holder 4)) (describe (Holder "four"))
    let set: Alias<int> = Tagged [ 3; 1; 2 ]

    for x in set do
        printf "%d;" x

    printfn " %d %A" (Seq.sum set) (List.ofSeq set)

    for s in Tagged [ "a"; "b" ] do
        printf "%s" s

    printfn ""
    0
