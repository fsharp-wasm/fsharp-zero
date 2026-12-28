/// `seq<'T>`: something that starts an enumeration, which is a function yielding the next element until `None`.
namespace FSharp.Zero.Prelude

/// stands for .NET's `KeyValuePair`, which enumerating a map yields
type KeyValue<'K, 'V> = { Key: 'K; Value: 'V }

type Sequence<'T> = { Start: unit -> (unit -> 'T option) }

module KeyValues =
    let New_xx (key: 'K) (value: 'V) : KeyValue<'K, 'V> = { Key = key; Value = value }

/// what `GetEnumerator` gives
type Enumerator<'T>(next: unit -> 'T option) =
    let mutable current = Unchecked.defaultof<'T>

    member _.Advance() =
        match next () with
        | Some x ->
            current <- x
            true
        | None -> false

    member _.Current = current

    interface System.IDisposable with
        member _.Dispose() = ()

module Enumerators =
    let MoveNext_ (items: Enumerator<'a>) = items.Advance()
    let get_Current_ (items: Enumerator<'a>) = items.Current

module Sequences =
    let make (start: unit -> (unit -> 'a option)) : Sequence<'a> = { Start = start }

    let ofList (list: 'a list) =
        make (fun () ->
            let rest = ref list

            fun () ->
                match rest.Value with
                | x :: more ->
                    rest.Value <- more
                    Some x
                | [] -> None)

    let ofArray (array: 'a[]) =
        make (fun () ->
            let next = ref 0

            fun () ->
                let i = next.Value

                if i < array.Length then
                    next.Value <- i + 1
                    Some array.[i]
                else
                    None)

    let ofString (text: string) =
        make (fun () ->
            let next = ref 0

            fun () ->
                let i = next.Value

                if i < text.Length then
                    next.Value <- i + 1
                    Some text.[i]
                else
                    None)

    let getEnumerator (source: Sequence<'a>) = Enumerator<'a>(source.Start())

    /// a type of the program that is a sequence, by what its `GetEnumerator` gives
    let ofOwn (start: 'source -> Enumerator<'a>) (source: 'source) : Sequence<'a> =
        make (fun () ->
            let items = start source
            fun () -> if items.Advance() then Some items.Current else None)

    let iterate (f: 'a -> unit) (source: Sequence<'a>) =
        let next = source.Start()
        let mutable more = true

        while more do
            match next () with
            | Some x -> f x
            | None -> more <- false

    let toList (source: Sequence<'a>) : 'a list =
        let mutable reversed = []
        iterate (fun x -> reversed <- x :: reversed) source
        let mutable result = []
        let mutable rest = reversed
        let mutable more = true

        while more do
            match rest with
            | x :: tail ->
                result <- x :: result
                rest <- tail
            | [] -> more <- false

        result

    let toArray (source: Sequence<'a>) : 'a[] =
        let list = toList source
        let mutable count = 0
        iterate (fun _ -> count <- count + 1) (ofList list)
        let result = Array.zeroCreate<'a> count
        let mutable i = 0

        iterate
            (fun x ->
                result.[i] <- x
                i <- i + 1)
            (ofList list)

        result

module SeqModuleCore =
    let range (first: 'a) (last: 'a) : Sequence<'a> =
        Sequences.make (fun () ->
            let current = ref first
            let ended = ref (last < first)

            fun () ->
                if ended.Value then
                    None
                else
                    let x = current.Value

                    if x = last then ended.Value <- true
                    else current.Value <- Wasm.successor x

                    Some x)
