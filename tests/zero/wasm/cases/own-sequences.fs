/// Types of the program that are sequences, and a constructor that goes on after it has made the object
module OwnSequences

open System.Collections
open System.Collections.Generic

type Countdown(from: int) =
    interface IEnumerable<int> with
        member _.GetEnumerator() : IEnumerator<int> =
            (seq { for i in from .. -1 .. 1 -> i }).GetEnumerator()

    interface IEnumerable with
        member this.GetEnumerator() : IEnumerator =
            (this :> IEnumerable<int>).GetEnumerator() :> IEnumerator

type Bag(first: int) as this =
    let items = ResizeArray<int>()
    do items.Add first

    new(entries: seq<int>) as that =
        Bag(0)
        then Seq.iter (fun e -> that.Add e) entries

    member _.Add item = items.Add item
    member _.Items = List.ofSeq items

[<EntryPoint>]
let main _ =
    let down = Countdown 3

    for x in down do
        printf "%d;" x

    printfn ""
    printfn "%A" (List.ofSeq down)
    printfn "%d %d" (Seq.sum down) (Seq.length (Seq.map ((*) 2) down))
    printfn "%A" (Bag [ 1; 2; 3 ]).Items
    0
