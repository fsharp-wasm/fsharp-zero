/// FSharp.Core's `Map` and `Set`: one persistent AVL tree, a set being a map without values.
namespace FSharp.Zero.Prelude

type Tree<'K, 'V> =
    | Leaf
    | Node of left: Tree<'K, 'V> * key: 'K * value: 'V * right: Tree<'K, 'V> * height: int

type MapOf<'K, 'V> = { Entries: Tree<'K, 'V> }
type SetOf<'T> = { Items: Tree<'T, unit> }

module Trees =
    let private height tree =
        match tree with
        | Leaf -> 0
        | Node(_, _, _, _, h) -> h

    let private node (left: Tree<'K, 'V>) key value (right: Tree<'K, 'V>) =
        let l = height left
        let r = height right
        Node(left, key, value, right, (if l > r then l else r) + 1)

    /// restores the invariant after an insertion or removal in one of the two subtrees
    let private balance (left: Tree<'K, 'V>) key value (right: Tree<'K, 'V>) =
        let l = height left
        let r = height right

        if l > r + 1 then
            match left with
            | Node(ll, lk, lv, lr, _) when height ll >= height lr -> node ll lk lv (node lr key value right)
            | Node(ll, lk, lv, Node(a, k, v, b, _), _) -> node (node ll lk lv a) k v (node b key value right)
            | _ -> node left key value right
        elif r > l + 1 then
            match right with
            | Node(rl, rk, rv, rr, _) when height rr >= height rl -> node (node left key value rl) rk rv rr
            | Node(Node(a, k, v, b, _), rk, rv, rr, _) -> node (node left key value a) k v (node b rk rv rr)
            | _ -> node left key value right
        else
            node left key value right

    let rec add (key: 'K) (value: 'V) (tree: Tree<'K, 'V>) : Tree<'K, 'V> =
        match tree with
        | Leaf -> Node(Leaf, key, value, Leaf, 1)
        | Node(l, k, v, r, h) ->
            let order = compare key k

            if order < 0 then balance (add key value l) k v r
            elif order > 0 then balance l k v (add key value r)
            else Node(l, key, value, r, h)

    let rec private removeMin (tree: Tree<'K, 'V>) : Tree<'K, 'V> =
        match tree with
        | Leaf -> Leaf
        | Node(Leaf, _, _, r, _) -> r
        | Node(l, k, v, r, _) -> balance (removeMin l) k v r

    let rec min (tree: Tree<'K, 'V>) : ('K * 'V) option =
        match tree with
        | Leaf -> None
        | Node(Leaf, k, v, _, _) -> Some(k, v)
        | Node(l, _, _, _, _) -> min l

    let rec max (tree: Tree<'K, 'V>) : ('K * 'V) option =
        match tree with
        | Leaf -> None
        | Node(_, k, v, Leaf, _) -> Some(k, v)
        | Node(_, _, _, r, _) -> max r

    let rec remove (key: 'K) (tree: Tree<'K, 'V>) : Tree<'K, 'V> =
        match tree with
        | Leaf -> Leaf
        | Node(l, k, v, r, _) ->
            let order = compare key k

            if order < 0 then balance (remove key l) k v r
            elif order > 0 then balance l k v (remove key r)
            else
                match l, min r with
                | Leaf, _ -> r
                | _, None -> l
                | _, Some(next, value) -> balance l next value (removeMin r)

    let rec find (key: 'K) (tree: Tree<'K, 'V>) : 'V option =
        match tree with
        | Leaf -> None
        | Node(l, k, v, r, _) ->
            let order = compare key k

            if order < 0 then find key l
            elif order > 0 then find key r
            else Some v

    /// from the greatest key down, so that consing gives ascending order
    let rec foldBack (f: 'K -> 'V -> 's -> 's) (tree: Tree<'K, 'V>) (state: 's) : 's =
        match tree with
        | Leaf -> state
        | Node(l, k, v, r, _) -> foldBack f l (f k v (foldBack f r state))

    let entries (tree: Tree<'K, 'V>) = foldBack (fun k v rest -> (k, v) :: rest) tree []
    let keys (tree: Tree<'K, 'V>) = foldBack (fun k _ rest -> k :: rest) tree []

module Collections =
    let mapPairs (map: MapOf<'K, 'V>) = Trees.entries map.Entries

    let mapEntries (map: MapOf<'K, 'V>) =
        Trees.foldBack (fun k v rest -> { Key = k; Value = v } :: rest) map.Entries []

    let setItems (set: SetOf<'T>) = Trees.keys set.Items

module MapModule =
    let private missing () =
        Wasm.keyNotFound "The given key was not present in the dictionary."

    let empty<'K, 'V when 'K: comparison> : MapOf<'K, 'V> = { Entries = Leaf }
    let add (key: 'K) (value: 'V) (map: MapOf<'K, 'V>) = { Entries = Trees.add key value map.Entries }
    let remove (key: 'K) (map: MapOf<'K, 'V>) = { Entries = Trees.remove key map.Entries }
    let tryFind (key: 'K) (map: MapOf<'K, 'V>) = Trees.find key map.Entries
    let containsKey (key: 'K) (map: MapOf<'K, 'V>) = OptionModule.isSome (tryFind key map)

    let find (key: 'K) (map: MapOf<'K, 'V>) =
        match tryFind key map with
        | Some value -> value
        | None -> missing ()

    let isEmpty (map: MapOf<'K, 'V>) = match map.Entries with Leaf -> true | _ -> false
    let count (map: MapOf<'K, 'V>) = Trees.foldBack (fun _ _ n -> n + 1) map.Entries 0
    let toList (map: MapOf<'K, 'V>) = Trees.entries map.Entries
    let toArray (map: MapOf<'K, 'V>) = ListModule.toArray (toList map)
    let toSeq (map: MapOf<'K, 'V>) = Sequences.ofList (toList map)
    let ofList (entries: ('K * 'V) list) = ListModule.fold (fun map (k, v) -> add k v map) empty<'K, 'V> entries
    let ofArray (entries: ('K * 'V)[]) = ArrayModule.fold (fun map (k, v) -> add k v map) empty<'K, 'V> entries
    let ofSeq (entries: Sequence<'K * 'V>) = ofList (Sequences.toList entries)

    let map (f: 'K -> 'V -> 'U) (source: MapOf<'K, 'V>) : MapOf<'K, 'U> =
        ofList (ListModule.map (fun (k, v) -> k, f k v) (toList source))

    let filter (f: 'K -> 'V -> bool) (map: MapOf<'K, 'V>) = ofList (ListModule.filter (fun (k, v) -> f k v) (toList map))

    let partition (f: 'K -> 'V -> bool) (map: MapOf<'K, 'V>) =
        let yes, no = ListModule.partition (fun (k, v) -> f k v) (toList map)
        ofList yes, ofList no

    let fold (f: 's -> 'K -> 'V -> 's) (state: 's) (map: MapOf<'K, 'V>) =
        ListModule.fold (fun state (k, v) -> f state k v) state (toList map)

    let foldBack (f: 'K -> 'V -> 's -> 's) (map: MapOf<'K, 'V>) (state: 's) = Trees.foldBack f map.Entries state
    let iter (f: 'K -> 'V -> unit) (map: MapOf<'K, 'V>) = ListModule.iter (fun (k, v) -> f k v) (toList map)
    let exists (f: 'K -> 'V -> bool) (map: MapOf<'K, 'V>) = ListModule.exists (fun (k, v) -> f k v) (toList map)
    let forall (f: 'K -> 'V -> bool) (map: MapOf<'K, 'V>) = ListModule.forall (fun (k, v) -> f k v) (toList map)

    let tryPick (f: 'K -> 'V -> 'U option) (map: MapOf<'K, 'V>) = ListModule.tryPick (fun (k, v) -> f k v) (toList map)

    let pick (f: 'K -> 'V -> 'U option) (map: MapOf<'K, 'V>) =
        match tryPick f map with
        | Some value -> value
        | None -> missing ()

    let tryFindKey (f: 'K -> 'V -> bool) (map: MapOf<'K, 'V>) = tryPick (fun k v -> if f k v then Some k else None) map

    let findKey (f: 'K -> 'V -> bool) (map: MapOf<'K, 'V>) =
        match tryFindKey f map with
        | Some key -> key
        | None -> missing ()

    let change (key: 'K) (f: 'V option -> 'V option) (map: MapOf<'K, 'V>) =
        match tryFind key map, f (tryFind key map) with
        | _, Some value -> add key value map
        | Some _, None -> remove key map
        | None, None -> map

    let keys (map: MapOf<'K, 'V>) = Sequences.ofList (Trees.keys map.Entries)
    let values (map: MapOf<'K, 'V>) = Sequences.ofList (ListModule.map (fun (_, v) -> v) (toList map))

module FSharpMap =
    let New (entries: Sequence<'K * 'V>) = MapModule.ofSeq entries
    let get_Count (map: MapOf<'K, 'V>) = MapModule.count map
    let get_IsEmpty (map: MapOf<'K, 'V>) = MapModule.isEmpty map
    let get_Item (map: MapOf<'K, 'V>) (key: 'K) = MapModule.find key map
    let get_Keys (map: MapOf<'K, 'V>) = MapModule.keys map
    let get_Values (map: MapOf<'K, 'V>) = MapModule.values map
    let ContainsKey (map: MapOf<'K, 'V>) (key: 'K) = MapModule.containsKey key map
    let TryFind (map: MapOf<'K, 'V>) (key: 'K) = MapModule.tryFind key map

    let TryGetValue (map: MapOf<'K, 'V>) (key: 'K, value: 'V ref) =
        match MapModule.tryFind key map with
        | Some found ->
            value.Value <- found
            true
        // unlike `Dictionary`, FSharp.Core's map leaves `value` as it was
        | None -> false

    let Add (map: MapOf<'K, 'V>) (key: 'K, value: 'V) = MapModule.add key value map
    let Remove (map: MapOf<'K, 'V>) (key: 'K) = MapModule.remove key map

module SetModule =
    let empty<'T when 'T: comparison> : SetOf<'T> = { Items = Leaf }
    let add (item: 'T) (set: SetOf<'T>) = { Items = Trees.add item () set.Items }
    let remove (item: 'T) (set: SetOf<'T>) = { Items = Trees.remove item set.Items }
    let contains (item: 'T) (set: SetOf<'T>) = OptionModule.isSome (Trees.find item set.Items)
    let singleton (item: 'T) = add item empty<'T>
    let isEmpty (set: SetOf<'T>) = match set.Items with Leaf -> true | _ -> false
    let count (set: SetOf<'T>) = Trees.foldBack (fun _ _ n -> n + 1) set.Items 0
    let toList (set: SetOf<'T>) = Trees.keys set.Items
    let toArray (set: SetOf<'T>) = ListModule.toArray (toList set)
    let toSeq (set: SetOf<'T>) = Sequences.ofList (toList set)
    let ofList (items: 'T list) = ListModule.fold (fun set item -> add item set) empty<'T> items
    let ofArray (items: 'T[]) = ArrayModule.fold (fun set item -> add item set) empty<'T> items
    let ofSeq (items: Sequence<'T>) = ofList (Sequences.toList items)
    let union (first: SetOf<'T>) (second: SetOf<'T>) = ListModule.fold (fun set item -> add item set) first (toList second)
    let unionMany (sets: Sequence<SetOf<'T>>) = ListModule.fold union empty<'T> (Sequences.toList sets)
    let filter (f: 'T -> bool) (set: SetOf<'T>) = ofList (ListModule.filter f (toList set))
    let intersect (first: SetOf<'T>) (second: SetOf<'T>) = filter (fun item -> contains item second) first
    let difference (first: SetOf<'T>) (second: SetOf<'T>) = filter (fun item -> not (contains item second)) first
    let isSubset (first: SetOf<'T>) (second: SetOf<'T>) = ListModule.forall (fun item -> contains item second) (toList first)
    let isSuperset (first: SetOf<'T>) (second: SetOf<'T>) = isSubset second first

    let partition (f: 'T -> bool) (set: SetOf<'T>) =
        let yes, no = ListModule.partition f (toList set)
        ofList yes, ofList no

    let map (f: 'T -> 'U) (set: SetOf<'T>) = ofList (ListModule.map f (toList set))
    let fold (f: 's -> 'T -> 's) (state: 's) (set: SetOf<'T>) = ListModule.fold f state (toList set)
    let foldBack (f: 'T -> 's -> 's) (set: SetOf<'T>) (state: 's) = ListModule.foldBack f (toList set) state
    let iter (f: 'T -> unit) (set: SetOf<'T>) = ListModule.iter f (toList set)
    let exists (f: 'T -> bool) (set: SetOf<'T>) = ListModule.exists f (toList set)
    let forall (f: 'T -> bool) (set: SetOf<'T>) = ListModule.forall f (toList set)

    let private bound (found: ('T * unit) option) =
        match found with
        | Some(item, _) -> item
        | None -> invalidArg "set" "The input set was empty."

    let minElement (set: SetOf<'T>) = bound (Trees.min set.Items)
    let maxElement (set: SetOf<'T>) = bound (Trees.max set.Items)

module FSharpSet =
    let New (items: Sequence<'T>) = SetModule.ofSeq items
    let get_Count (set: SetOf<'T>) = SetModule.count set
    let get_IsEmpty (set: SetOf<'T>) = SetModule.isEmpty set
    let Contains (set: SetOf<'T>) (item: 'T) = SetModule.contains item set
    let Add (set: SetOf<'T>) (item: 'T) = SetModule.add item set
    let Remove (set: SetOf<'T>) (item: 'T) = SetModule.remove item set
    let IsSubsetOf (set: SetOf<'T>) (other: SetOf<'T>) = SetModule.isSubset set other

/// `+` and `-` on sets
module SetOperators =
    let op_Addition (first: SetOf<'T>) (second: SetOf<'T>) = SetModule.union first second
    let op_Subtraction (first: SetOf<'T>) (second: SetOf<'T>) = SetModule.difference first second
