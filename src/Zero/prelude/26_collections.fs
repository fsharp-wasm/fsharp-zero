/// `Map` and `Set` are `fsharp-wasm-core`'s, compiled as they are.  Here is what its front end does and fsz's does
/// not: make the comparison for what creates one, and turn what returns or takes a sequence.  A function here takes
/// the place of one of the same name there.
namespace FSharp.Zero.Prelude

module MapModule =
    module Core = FSharp.Wasm.Core.MapModule

    let empty<'K, 'V when 'K: comparison> : Core.MapHandle<'K, 'V> = Core.empty compare
    let ofList (pairs: ('K * 'V) list) = Core.ofList compare pairs
    let ofArray (pairs: ('K * 'V)[]) = Core.ofArray compare pairs
    let ofSeq (pairs: Sequence<'K * 'V>) = ofList (Sequences.toList pairs)
    let toSeq (map: Core.MapHandle<'K, 'V>) = Sequences.ofList (Core.toList map)
    let map (f: 'K -> 'V -> 'U) (source: Core.MapHandle<'K, 'V>) = Core.mapValues f source
    let keys (map: Core.MapHandle<'K, 'V>) = Sequences.ofList (Core.foldBack (fun k _ rest -> k :: rest) map [])
    let values (map: Core.MapHandle<'K, 'V>) = Sequences.ofList (Core.foldBack (fun _ v rest -> v :: rest) map [])
    let forall (f: 'K -> 'V -> bool) (map: Core.MapHandle<'K, 'V>) = Core.forAll f map

module FSharpMap =
    module Core = FSharp.Wasm.Core.MapModule

    let New (pairs: Sequence<'K * 'V>) = MapModule.ofSeq pairs
    // `m.Add(key, value)` takes the two as one
    let Add (map: Core.MapHandle<'K, 'V>) (key: 'K, value: 'V) = Core.add key value map
    let get_Keys (map: Core.MapHandle<'K, 'V>) = MapModule.keys map
    let get_Values (map: Core.MapHandle<'K, 'V>) = MapModule.values map

    let TryGetValue (map: Core.MapHandle<'K, 'V>) (key: 'K, value: 'V ref) =
        match Core.tryFind key map with
        | Some found ->
            value.Value <- found
            true
        // unlike `Dictionary`, FSharp.Core's map leaves `value` as it was
        | None -> false

module SetModule =
    module Core = FSharp.Wasm.Core.SetModule

    let empty<'T when 'T: comparison> : Core.SetHandle<'T> = Core.empty compare
    let singleton (item: 'T) = Core.singleton compare item
    let ofList (items: 'T list) = Core.ofList compare items
    let ofArray (items: 'T[]) = Core.ofArray compare items
    let ofSeq (items: Sequence<'T>) = ofList (Sequences.toList items)
    let toSeq (set: Core.SetHandle<'T>) = Sequences.ofList (Core.toList set)
    let map (f: 'T -> 'U) (set: Core.SetHandle<'T>) = Core.map f set compare
    let forall (f: 'T -> bool) (set: Core.SetHandle<'T>) = Core.forAll f set

    let unionMany (sets: Sequence<Core.SetHandle<'T>>) =
        ListModule.fold Core.union empty<'T> (Sequences.toList sets)

    let intersectMany (sets: Sequence<Core.SetHandle<'T>>) =
        match Sequences.toList sets with
        | [] -> invalidArg "sets" "The input sequence was empty."
        | first :: rest -> ListModule.fold Core.intersect first rest

module FSharpSet =
    let New (items: Sequence<'T>) = SetModule.ofSeq items

/// what the printer, equality and hashing read a map or set as
module Collections =
    module Maps = FSharp.Wasm.Core.MapModule
    module Sets = FSharp.Wasm.Core.SetModule

    let mapPairs (map: Maps.MapHandle<'K, 'V>) = Maps.toList map

    let mapEntries (map: Maps.MapHandle<'K, 'V>) =
        Maps.foldBack (fun k v rest -> { Key = k; Value = v } :: rest) map []

    let setItems (set: Sets.SetHandle<'T>) = Sets.toList set
