/// The functions of FSharp.Core's `Operators` that are ordinary F#, and the members of its small types.
/// A module is named after the FSharp.Core module or type whose functions it replaces.
namespace FSharp.Zero.Prelude

module Operators =
    let op_ComposeRight (f: 'a -> 'b) (g: 'b -> 'c) (x: 'a) : 'c = g (f x)
    let op_ComposeLeft (g: 'b -> 'c) (f: 'a -> 'b) (x: 'a) : 'c = g (f x)
    let op_PipeRight2 (first: 'a, second: 'b) (f: 'a -> 'b -> 'c) : 'c = f first second
    let op_PipeRight3 (first: 'a, second: 'b, third: 'c) (f: 'a -> 'b -> 'c -> 'd) : 'd = f first second third
    let op_PipeLeft2 (f: 'a -> 'b -> 'c) (first: 'a, second: 'b) : 'c = f first second
    let op_PipeLeft3 (f: 'a -> 'b -> 'c -> 'd) (first: 'a, second: 'b, third: 'c) : 'd = f first second third
    let seq (source: Sequence<'a>) = source

    let defaultArg (value: 'a option) (fallback: 'a) = match value with Some x -> x | None -> fallback
    let defaultIfNull (fallback: 'a) (value: 'a) = match box value with null -> fallback | _ -> value
    let defaultValueArg (value: 'a voption) (fallback: 'a) = match value with ValueSome x -> x | ValueNone -> fallback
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

    let (|Null|NonNull|) (value: 'a) =
        match box value with
        | null -> Choice1Of2()
        | _ -> Choice2Of2 value

    let nonNull (value: 'a) =
        match box value with
        | null -> raise (System.NullReferenceException())
        | _ -> value

    let (|Failure|_|) (error: exn) = if Wasm.exceptionKind error = 0 then Some error.Message else None

    let Failure (message: string) : exn = System.Exception message

    let inline pown (x: ^T) (n: int) =
        let mutable result = LanguagePrimitives.GenericOne< ^T >
        let mutable factor = x
        let mutable k = if n < 0 then -n else n

        while k > 0 do
            if k % 2 = 1 then result <- result * factor
            factor <- factor * factor
            k <- k / 2

        if n < 0 then LanguagePrimitives.GenericOne< ^T > / result else result

module Unchecked =
    let nonNull (value: 'a) = value
    let equals (a: 'a) (b: 'a) : bool when 'a: equality = a = b

/// `OptimizedClosures`: a function of several arguments is called with all of them at once anyway
module FSharpFunc =
    let Adapt (f: 'a -> 'b) = f

module IntrinsicFunctions =
    let Dispose (resource: 'T) =
        match box resource with
        | :? System.IDisposable as resource -> resource.Dispose()
        | _ -> ()

    /// `this` of an `as this` constructor, which must have been made
    let CheckThis (value: 'a) =
        match box value with
        | null -> invalidOp "The initialization of an object or value resulted in an object or value being accessed recursively before it was fully initialized."
        | _ -> value

    let FailStaticInit () : unit =
        invalidOp "The static initialization of a file or type resulted in a value being accessed before it was fully initialized."

    let FailInit () : unit =
        invalidOp "The initialization of an object or value resulted in an object or value being accessed recursively before it was fully initialized."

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

    let get_Item (list: 'a list) (index: int) =
        let mutable rest = list

        for _ in 1 .. index do
            rest <- get_Tail rest

        get_Head rest

/// `count` integers from `first`, `step` apart
module IntRanges =
    let count (first: int) (step: int) (last: int) : int =
        if step = 0 then invalidArg "step" "The step of a range cannot be zero."
        elif (step > 0 && last < first) || (step < 0 && last > first) then 0
        else int ((int64 last - int64 first) / int64 step) + 1

module Sorting =
    /// stable merge sort; `items` is used as scratch, the result is `items` or a buffer of its size
    let merge (order: 'a -> 'a -> int) (items: 'a[]) : 'a[] =
        let length = items.Length
        let mutable source = items
        let mutable target = Array.zeroCreate<'a> length
        let mutable width = 1

        while width < length do
            let mutable start = 0

            while start < length do
                let middle = if length - start > width then start + width else length
                let finish = if length - middle > width then middle + width else length
                let mutable left = start
                let mutable right = middle

                for at in start .. finish - 1 do
                    if left < middle && (right >= finish || order source.[left] source.[right] <= 0) then
                        target.[at] <- source.[left]
                        left <- left + 1
                    else
                        target.[at] <- source.[right]
                        right <- right + 1

                start <- finish

            let merged = target
            target <- source
            source <- merged
            width <- if width > length / 2 then length else width * 2

        source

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

    let toArray (option: 'a option) = match option with Some x -> [| x |] | None -> [||]
    let foldBack (f: 'a -> 's -> 's) option (state: 's) = match option with Some x -> f x state | None -> state
    let ofObj (value: 'a) = match box value with null -> None | _ -> Some value

    let map3 (f: 'a -> 'b -> 'c -> 'd) first second third =
        match first, second, third with
        | Some x, Some y, Some z -> Some(f x y z)
        | _ -> None

module ValueOption =
    let isSome (option: 'a voption) = match option with ValueSome _ -> true | ValueNone -> false
    let isNone (option: 'a voption) = match option with ValueSome _ -> false | ValueNone -> true
    let get (option: 'a voption) =
        match option with
        | ValueSome x -> x
        | ValueNone -> invalidArg "voption" "The option value was None"

    let toOption (option: 'a voption) = match option with ValueSome x -> Some x | ValueNone -> None
    let ofOption (option: 'a option) = match option with Some x -> ValueSome x | None -> ValueNone
    let map (f: 'a -> 'b) option = match option with ValueSome x -> ValueSome(f x) | ValueNone -> ValueNone
    let bind (f: 'a -> 'b voption) option = match option with ValueSome x -> f x | ValueNone -> ValueNone
    let defaultValue (fallback: 'a) option = match option with ValueSome x -> x | ValueNone -> fallback
    let defaultWith (fallback: unit -> 'a) option = match option with ValueSome x -> x | ValueNone -> fallback ()
    let orElse (other: 'a voption) option = match option with ValueSome _ -> option | ValueNone -> other
    let orElseWith (other: unit -> 'a voption) option = match option with ValueSome _ -> option | ValueNone -> other ()
    let iter (f: 'a -> unit) option = match option with ValueSome x -> f x | ValueNone -> ()
    let filter (f: 'a -> bool) option = match option with ValueSome x when f x -> option | _ -> ValueNone
    let exists (f: 'a -> bool) option = match option with ValueSome x -> f x | ValueNone -> false
    let forall (f: 'a -> bool) option = match option with ValueSome x -> f x | ValueNone -> true
    let contains (value: 'a) option = match option with ValueSome x -> x = value | ValueNone -> false
    let count (option: 'a voption) = match option with ValueSome _ -> 1 | ValueNone -> 0
    let fold (f: 's -> 'a -> 's) (state: 's) option = match option with ValueSome x -> f state x | ValueNone -> state
    let toList (option: 'a voption) = match option with ValueSome x -> [ x ] | ValueNone -> []

    let map2 (f: 'a -> 'b -> 'c) first second =
        match first, second with
        | ValueSome x, ValueSome y -> ValueSome(f x y)
        | _ -> ValueNone

    let map3 (f: 'a -> 'b -> 'c -> 'd) first second third =
        match first, second, third with
        | ValueSome x, ValueSome y, ValueSome z -> ValueSome(f x y z)
        | _ -> ValueNone
    let toArray (option: 'a voption) = match option with ValueSome x -> [| x |] | ValueNone -> [||]
    let flatten (option: 'a voption voption) = match option with ValueSome x -> x | ValueNone -> ValueNone

module FSharpValueOption =
    let get_IsSome (option: 'a voption) = ValueOption.isSome option
    let get_IsNone (option: 'a voption) = ValueOption.isNone option
    let get_Value (option: 'a voption) = ValueOption.get option

module ResultModule =
    let map (f: 'a -> 'b) (result: Result<'a, 'e>) : Result<'b, 'e> =
        match result with
        | Ok x -> Ok(f x)
        | Error e -> Error e

    let mapError (f: 'e -> 'f) (result: Result<'a, 'e>) : Result<'a, 'f> =
        match result with
        | Ok x -> Ok x
        | Error e -> Error(f e)

    let bind (f: 'a -> Result<'b, 'e>) (result: Result<'a, 'e>) : Result<'b, 'e> =
        match result with
        | Ok x -> f x
        | Error e -> Error e

    let isOk (result: Result<'a, 'e>) = match result with Ok _ -> true | Error _ -> false
    let isError (result: Result<'a, 'e>) = match result with Ok _ -> false | Error _ -> true
    let defaultValue (fallback: 'a) (result: Result<'a, 'e>) = match result with Ok x -> x | Error _ -> fallback
    let defaultWith (fallback: 'e -> 'a) (result: Result<'a, 'e>) = match result with Ok x -> x | Error e -> fallback e
    let count (result: Result<'a, 'e>) = match result with Ok _ -> 1 | Error _ -> 0
    let fold (f: 's -> 'a -> 's) (state: 's) (result: Result<'a, 'e>) = match result with Ok x -> f state x | Error _ -> state
    let foldBack (f: 'a -> 's -> 's) (result: Result<'a, 'e>) (state: 's) = match result with Ok x -> f x state | Error _ -> state
    let exists (f: 'a -> bool) (result: Result<'a, 'e>) = match result with Ok x -> f x | Error _ -> false
    let forall (f: 'a -> bool) (result: Result<'a, 'e>) = match result with Ok x -> f x | Error _ -> true
    let contains (value: 'a) (result: Result<'a, 'e>) = match result with Ok x -> x = value | Error _ -> false
    let iter (f: 'a -> unit) (result: Result<'a, 'e>) = match result with Ok x -> f x | Error _ -> ()
    let toList (result: Result<'a, 'e>) = match result with Ok x -> [ x ] | Error _ -> []
    let toArray (result: Result<'a, 'e>) = match result with Ok x -> [| x |] | Error _ -> [||]
    let toOption (result: Result<'a, 'e>) = match result with Ok x -> Some x | Error _ -> None
    let toValueOption (result: Result<'a, 'e>) = match result with Ok x -> ValueSome x | Error _ -> ValueNone
