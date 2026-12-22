/// The functions of FSharp.Core's `Operators` that are ordinary F#, and the members of its small types.
/// A module is named after the FSharp.Core module or type whose functions it replaces.
namespace FSharp.Zero.Prelude

module Operators =
    let op_ComposeRight (f: 'a -> 'b) (g: 'b -> 'c) (x: 'a) : 'c = g (f x)
    let op_ComposeLeft (g: 'b -> 'c) (f: 'a -> 'b) (x: 'a) : 'c = g (f x)
    let seq (source: Sequence<'a>) = source
    let defaultArg (value: 'a option) (fallback: 'a) = match value with Some x -> x | None -> fallback
    let fst (first: 'a, _: 'b) = first
    let snd (_: 'a, second: 'b) = second
    let ignore (_: 'a) = ()
    // one thread: there is nothing to lock out
    let lock (_: 'l) (f: unit -> 'a) = f ()
    let id (value: 'a) = value
    let (|KeyValue|) (pair: KeyValue<'k, 'v>) = pair.Key, pair.Value

    /// `[ a .. b ]`; stops at `b` without computing its successor, which may not exist
    let op_Range (first: 'a) (last: 'a) =
        SeqModuleCore.range first last

    let inline op_RangeStep (first: ^T) (step: ^T) (last: ^T) : Sequence< ^T > =
        let zero = Wasm.zero< ^T > ()
        if step = zero then invalidArg "step" "The step of a range cannot be zero."

        Sequences.make (fun () ->
            let current = ref first
            let ended = ref (if zero < step then last < first else first < last)

            fun () ->
                if ended.Value then
                    None
                else
                    let x = current.Value
                    let next = x + step
                    // past the end, or wrapped around the type's limit
                    ended.Value <- (if zero < step then last < next || next < x else next < last || x < next)
                    current.Value <- next
                    Some x)

    let (|Failure|_|) (error: exn) = if Wasm.exceptionKind error = 0 then Some error.Message else None

    let inline pown (x: ^T) (n: int) =
        let mutable result = LanguagePrimitives.GenericOne< ^T >
        let mutable factor = x
        let mutable k = if n < 0 then -n else n

        while k > 0 do
            if k % 2 = 1 then result <- result * factor
            factor <- factor * factor
            k <- k / 2

        if n < 0 then LanguagePrimitives.GenericOne< ^T > / result else result

module FSharpOption =
    let get_IsSome (option: 'a option) = match option with Some _ -> true | None -> false
    let get_IsNone (option: 'a option) = match option with Some _ -> false | None -> true

    let get_Value (option: 'a option) =
        match option with
        | Some value -> value
        | None -> invalidArg "option" "The option value was None"

module FSharpRef =
    let get_Value (cell: 'a ref) = cell.contents
    let set_Value (cell: 'a ref) (value: 'a) = cell.contents <- value

module FSharpList =
    let get_Head (list: 'a list) =
        match list with
        | head :: _ -> head
        | [] -> invalidArg "list" "The input list was empty."

    let get_Tail (list: 'a list) =
        match list with
        | _ :: tail -> tail
        | [] -> invalidArg "list" "The input list was empty."

    let get_IsEmpty (list: 'a list) = match list with [] -> true | _ -> false

    let get_Length (list: 'a list) =
        let mutable n = 0
        let mutable rest = list

        while not (get_IsEmpty rest) do
            n <- n + 1
            rest <- get_Tail rest

        n

module OptionModule =
    let isSome (option: 'a option) = match option with Some _ -> true | None -> false
    let isNone (option: 'a option) = match option with Some _ -> false | None -> true
    let get (option: 'a option) = FSharpOption.get_Value option
    let map (f: 'a -> 'b) option = match option with Some x -> Some(f x) | None -> None
    let bind (f: 'a -> 'b option) option = match option with Some x -> f x | None -> None
    let defaultValue (fallback: 'a) option = match option with Some x -> x | None -> fallback
    let defaultWith (fallback: unit -> 'a) option = match option with Some x -> x | None -> fallback ()
    let orElse (other: 'a option) option = match option with Some _ -> option | None -> other
    let orElseWith (other: unit -> 'a option) option = match option with Some _ -> option | None -> other ()
    let iter (f: 'a -> unit) option = match option with Some x -> f x | None -> ()
    let filter (f: 'a -> bool) option = match option with Some x when f x -> option | _ -> None
    let exists (f: 'a -> bool) option = match option with Some x -> f x | None -> false
    let forall (f: 'a -> bool) option = match option with Some x -> f x | None -> true
    let contains (value: 'a) option = match option with Some x -> x = value | None -> false
    let count (option: 'a option) = match option with Some _ -> 1 | None -> 0
    let toList (option: 'a option) = match option with Some x -> [ x ] | None -> []
    let flatten (option: 'a option option) = match option with Some x -> x | None -> None

    let map2 (f: 'a -> 'b -> 'c) first second =
        match first, second with
        | Some x, Some y -> Some(f x y)
        | _ -> None

    let fold (f: 's -> 'a -> 's) (state: 's) option = match option with Some x -> f state x | None -> state
