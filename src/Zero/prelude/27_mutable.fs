/// The mutable collections of .NET that F# code uses, and `Lazy`.  A method is found as `Name_signature`
/// (c char, s string, i int, q sequence, f function, x the type's own element); the enumeration order of the
/// hashed ones is .NET's.
namespace FSharp.Zero.Prelude

type ResizeArray<'T> =
    { mutable Items: 'T[]
      mutable Count: int }

type Entry<'K, 'V> =
    { mutable Hash: int
      /// the next entry of the bucket, or of the free list
      mutable Next: int
      mutable Key: 'K
      mutable Value: 'V
      mutable Used: bool }

type Dictionary<'K, 'V> =
    { mutable Buckets: int[]
      mutable Slots: Entry<'K, 'V>[]
      /// slots ever taken, the freed ones among them
      mutable Filled: int
      mutable Free: int
      mutable Freed: int
      /// None for the structural equality and hash of the key, which then cost no call through a comparer
      Comparer: System.Collections.Generic.IEqualityComparer<'K> option }

type ConditionalWeakTable<'K, 'V> = { Entries: Dictionary<'K, 'V> }

type HashSet<'T> = { Table: Dictionary<'T, unit> }

type Queue<'T> =
    { mutable Ring: 'T[]
      mutable Head: int
      mutable Size: int }

type Stack<'T> = { Pile: ResizeArray<'T> }

type StringBuilder = { Buffer: ResizeArray<char> }

/// classes, because a node and a list are equal only to themselves
type LinkedListNode<'T> =
    val mutable Item: 'T
    val mutable Before: LinkedListNode<'T>
    val mutable After: LinkedListNode<'T>
    /// the list that holds the node, if one does
    val mutable Owner: LinkedList<'T>

    new(item: 'T) =
        { Item = item
          Before = Unchecked.defaultof<_>
          After = Unchecked.defaultof<_>
          Owner = Unchecked.defaultof<_> }

and LinkedList<'T> =
    val mutable Head: LinkedListNode<'T>
    val mutable Tail: LinkedListNode<'T>
    val mutable Size: int

    new() = { Head = Unchecked.defaultof<_>; Tail = Unchecked.defaultof<_>; Size = 0 }

type Deferred<'T> =
    { mutable Done: 'T option
      mutable Make: unit -> 'T }

module private Guard =
    let index (i: int) (count: int) =
        if i < 0 || i >= count then
            raise (
                System.ArgumentOutOfRangeException(
                    "index",
                    "Index was out of range. Must be non-negative and less than the size of the collection."
                )
            )

    let nonEmpty (count: int) (what: string) =
        if count = 0 then invalidOp what

module ResizeArrays =
    let New_ () : ResizeArray<'T> = { Items = Array.zeroCreate 4; Count = 0 }
    let New_i (capacity: int) : ResizeArray<'T> = { Items = Array.zeroCreate (if capacity > 4 then capacity else 4); Count = 0 }

    let private reserve (list: ResizeArray<'T>) (extra: int) =
        if list.Count + extra > list.Items.Length then
            let mutable size = list.Items.Length * 2

            while size < list.Count + extra do
                size <- size * 2

            let items: 'T[] = Array.zeroCreate size
            ArrayModule.blit list.Items 0 items 0 list.Count
            list.Items <- items

    let Add_x (list: ResizeArray<'T>) (item: 'T) =
        reserve list 1
        list.Items.[list.Count] <- item
        list.Count <- list.Count + 1

    let AddRange_q (list: ResizeArray<'T>) (items: Sequence<'T>) =
        for item in Sequences.toArray items do
            Add_x list item

    let New_q (items: Sequence<'T>) : ResizeArray<'T> =
        let list: ResizeArray<'T> = New_ ()
        AddRange_q list items
        list

    let get_Count_ (list: ResizeArray<'T>) = list.Count

    let get_Item_i (list: ResizeArray<'T>) (i: int) =
        Guard.index i list.Count
        list.Items.[i]

    let set_Item_ix (list: ResizeArray<'T>) (i: int) (item: 'T) =
        Guard.index i list.Count
        list.Items.[i] <- item

    let Clear_ (list: ResizeArray<'T>) = list.Count <- 0
    let ToArray_ (list: ResizeArray<'T>) = ArrayModule.sub list.Items 0 list.Count

    /// over the elements the list has now
    let GetEnumerator_ (list: ResizeArray<'T>) =
        Sequences.getEnumerator (Sequences.ofArray (ToArray_ list))

    let items (list: ResizeArray<'T>) : 'T list =
        let mutable result = []

        for i in list.Count - 1 .. -1 .. 0 do
            result <- list.Items.[i] :: result

        result

    let Insert_ix (list: ResizeArray<'T>) (at: int) (item: 'T) =
        if at < 0 || at > list.Count then Guard.index at list.Count
        reserve list 1
        ArrayModule.blit list.Items at list.Items (at + 1) (list.Count - at)
        list.Items.[at] <- item
        list.Count <- list.Count + 1

    let RemoveAt_i (list: ResizeArray<'T>) (at: int) =
        Guard.index at list.Count
        ArrayModule.blit list.Items (at + 1) list.Items at (list.Count - at - 1)
        list.Count <- list.Count - 1

    let RemoveRange_ii (list: ResizeArray<'T>) (start: int) (count: int) =
        if start < 0 || count < 0 || start + count > list.Count then invalidArg "count" "Offset and length were out of bounds for the array."
        ArrayModule.blit list.Items (start + count) list.Items start (list.Count - start - count)
        list.Count <- list.Count - count

    let GetRange_ii (list: ResizeArray<'T>) (start: int) (count: int) =
        { Items = ArrayModule.sub list.Items start count; Count = count }

    let IndexOf_x (list: ResizeArray<'T>) (item: 'T) =
        let mutable i = 0

        while i < list.Count && not (list.Items.[i] = item) do
            i <- i + 1

        if i < list.Count then i else -1

    let Contains_x (list: ResizeArray<'T>) (item: 'T) = IndexOf_x list item >= 0

    let Remove_x (list: ResizeArray<'T>) (item: 'T) =
        let at = IndexOf_x list item
        if at >= 0 then RemoveAt_i list at
        at >= 0

    let FindIndex_f (list: ResizeArray<'T>) (test: 'T -> bool) =
        let mutable i = 0

        while i < list.Count && not (test list.Items.[i]) do
            i <- i + 1

        if i < list.Count then i else -1

    let Exists_f (list: ResizeArray<'T>) (test: 'T -> bool) = FindIndex_f list test >= 0
    let TrueForAll_f (list: ResizeArray<'T>) (test: 'T -> bool) = FindIndex_f list (fun x -> not (test x)) < 0

    let Find_f (list: ResizeArray<'T>) (test: 'T -> bool) =
        let at = FindIndex_f list test
        if at >= 0 then list.Items.[at] else Unchecked.defaultof<'T>

    let FindAll_f (list: ResizeArray<'T>) (test: 'T -> bool) =
        let found: ResizeArray<'T> = New_ ()

        for i in 0 .. list.Count - 1 do
            if test list.Items.[i] then Add_x found list.Items.[i]

        found

    let RemoveAll_f (list: ResizeArray<'T>) (test: 'T -> bool) =
        let mutable kept = 0

        for i in 0 .. list.Count - 1 do
            if not (test list.Items.[i]) then
                list.Items.[kept] <- list.Items.[i]
                kept <- kept + 1

        let removed = list.Count - kept
        list.Count <- kept
        removed

    let ForEach_f (list: ResizeArray<'T>) (action: 'T -> unit) =
        for i in 0 .. list.Count - 1 do
            action list.Items.[i]

    let private replace (list: ResizeArray<'T>) (items: 'T[]) = ArrayModule.blit items 0 list.Items 0 list.Count
    let Sort_ (list: ResizeArray<'T>) = replace list (ArrayModule.sort (ToArray_ list))
    let Sort_f (list: ResizeArray<'T>) (compareWith: 'T -> 'T -> int) = replace list (ArrayModule.sortWith compareWith (ToArray_ list))

    let Sort_o (list: ResizeArray<'T>) (comparer: System.Collections.Generic.IComparer<'T>) =
        Sort_f list (fun a b -> comparer.Compare(a, b))
    let Reverse_ (list: ResizeArray<'T>) = replace list (ArrayModule.rev (ToArray_ list))

module HashIdentity =
    let Structural<'T when 'T: equality> : System.Collections.Generic.IEqualityComparer<'T> =
        { new System.Collections.Generic.IEqualityComparer<'T> with
            member _.Equals(a, b) = a = b
            member _.GetHashCode a = hash a }

    let Reference<'T> : System.Collections.Generic.IEqualityComparer<'T> =
        { new System.Collections.Generic.IEqualityComparer<'T> with
            member _.Equals(a, b) = System.Object.ReferenceEquals(box a, box b)
            member _.GetHashCode a = Wasm.identityHash a }

    let FromFunctions (hashOf: 'T -> int) (same: 'T -> 'T -> bool) : System.Collections.Generic.IEqualityComparer<'T> =
        { new System.Collections.Generic.IEqualityComparer<'T> with
            member _.Equals(a, b) = same a b
            member _.GetHashCode a = hashOf a }

module ComparisonIdentity =
    let FromFunction (order: 'T -> 'T -> int) : System.Collections.Generic.IComparer<'T> =
        { new System.Collections.Generic.IComparer<'T> with
            member _.Compare(a, b) = order a b }

    let Structural<'T when 'T: comparison> : System.Collections.Generic.IComparer<'T> = FromFunction compare

/// `Comparer<'T>.Create`
module Comparers =
    let Create_f (order: 'T -> 'T -> int) = ComparisonIdentity.FromFunction order
    let Compare_xx (comparer: System.Collections.Generic.IComparer<'T>) (a: 'T) (b: 'T) = comparer.Compare(a, b)

/// the two ordinal comparers of `System.StringComparer`: equality, hash and order
module StringComparers =
    let private make (same: string -> string -> bool) (hashOf: string -> int) (order: string -> string -> int) =
        { new System.Collections.Generic.IEqualityComparer<string> with
            member _.Equals(a, b) = same a b
            member _.GetHashCode a = hashOf a
          interface System.Collections.Generic.IComparer<string> with
            member _.Compare(a, b) = order a b }

    let private ordinal = make (=) hash compare

    let private upper (text: string) =
        if isNull text then text else text.ToUpperInvariant()

    let private ordinalIgnoreCase =
        make (fun a b -> upper a = upper b) (fun a -> hash (upper a)) (fun a b -> compare (upper a) (upper b))

    let get_Ordinal_ () = ordinal
    let get_OrdinalIgnoreCase_ () = ordinalIgnoreCase

module Dictionaries =
    let private empty (capacity: int) comparer : Dictionary<'K, 'V> =
        { Buckets = Array.zeroCreate capacity
          Slots = Array.zeroCreate capacity
          Filled = 0
          Free = -1
          Freed = 0
          Comparer = comparer }

    let private atLeast (capacity: int) = if capacity > 4 then capacity else 4

    let New_ () : Dictionary<'K, 'V> = empty 4 None
    let New_i (capacity: int) : Dictionary<'K, 'V> = empty (atLeast capacity) None
    let New_e (comparer: System.Collections.Generic.IEqualityComparer<'K>) : Dictionary<'K, 'V> = empty 4 (Some comparer)

    let New_ie (capacity: int) (comparer: System.Collections.Generic.IEqualityComparer<'K>) : Dictionary<'K, 'V> =
        empty (atLeast capacity) (Some comparer)

    let private hashOf (table: Dictionary<'K, 'V>) (key: 'K) =
        match table.Comparer with
        | None -> hash key
        | Some comparer -> comparer.GetHashCode key

    let private same (table: Dictionary<'K, 'V>) (a: 'K) (b: 'K) =
        match table.Comparer with
        | None -> a = b
        | Some comparer -> comparer.Equals(a, b)

    // a bucket holds the slot's number plus one, so that 0 is empty
    let private bucket (table: Dictionary<'K, 'V>) (hash: int) =
        (hash &&& 2147483647) % table.Buckets.Length

    let private find (table: Dictionary<'K, 'V>) (key: 'K) =
        let h = hashOf table key
        let mutable i = table.Buckets.[bucket table h] - 1

        while i >= 0 && not (table.Slots.[i].Hash = h && same table table.Slots.[i].Key key) do
            i <- table.Slots.[i].Next

        i

    let private link (table: Dictionary<'K, 'V>) (i: int) =
        let b = bucket table table.Slots.[i].Hash
        table.Slots.[i].Next <- table.Buckets.[b] - 1
        table.Buckets.[b] <- i + 1

    let private grow (table: Dictionary<'K, 'V>) =
        let slots: Entry<'K, 'V>[] = Array.zeroCreate (table.Slots.Length * 2)
        ArrayModule.blit table.Slots 0 slots 0 table.Filled
        table.Slots <- slots
        table.Buckets <- Array.zeroCreate slots.Length

        for i in 0 .. table.Filled - 1 do
            link table i

    let private insert (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V) =
        let i =
            if table.Freed > 0 then
                let i = table.Free
                table.Free <- table.Slots.[i].Next
                table.Freed <- table.Freed - 1
                i
            else
                if table.Filled = table.Slots.Length then grow table
                table.Filled <- table.Filled + 1
                table.Filled - 1

        table.Slots.[i] <- { Hash = hashOf table key; Next = -1; Key = key; Value = value; Used = true }
        link table i

    let set_Item_xx (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V) =
        match find table key with
        | -1 -> insert table key value
        | i -> table.Slots.[i].Value <- value

    let TryAdd_xx (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V) =
        if find table key >= 0 then
            false
        else
            insert table key value
            true

    let Add_xx (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V) =
        if not (TryAdd_xx table key value) then
            invalidArg "key" "An item with the same key has already been added."

    let ContainsKey_x (table: Dictionary<'K, 'V>) (key: 'K) = find table key >= 0

    // `ConcurrentDictionary` is this table too: there are no threads.  Its constructors also take a number of them,
    // and its own order of enumeration is unspecified.
    let New_ii (_: int) (capacity: int) : Dictionary<'K, 'V> = New_i capacity

    let New_iie (_: int) (capacity: int) (comparer: System.Collections.Generic.IEqualityComparer<'K>) : Dictionary<'K, 'V> =
        New_ie capacity comparer

    let get_Item_x (table: Dictionary<'K, 'V>) (key: 'K) =
        match find table key with
        | -1 -> Wasm.keyNotFound "The given key was not present in the dictionary."
        | i -> table.Slots.[i].Value

    let TryGetValue_xx (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V ref) =
        match find table key with
        | -1 ->
            value.Value <- Unchecked.defaultof<'V>
            false
        | i ->
            value.Value <- table.Slots.[i].Value
            true

    let Remove_x (table: Dictionary<'K, 'V>) (key: 'K) =
        let h = hashOf table key
        let b = bucket table h
        let mutable previous = -1
        let mutable i = table.Buckets.[b] - 1

        while i >= 0 && not (table.Slots.[i].Hash = h && same table table.Slots.[i].Key key) do
            previous <- i
            i <- table.Slots.[i].Next

        if i >= 0 then
            let next = table.Slots.[i].Next

            if previous < 0 then table.Buckets.[b] <- next + 1
            else table.Slots.[previous].Next <- next

            table.Slots.[i].Used <- false
            table.Slots.[i].Next <- table.Free
            table.Free <- i
            table.Freed <- table.Freed + 1

        i >= 0

    /// what the factory made is added unless the factory has added the key itself
    let GetOrAdd_xf (table: Dictionary<'K, 'V>) (key: 'K) (make: 'K -> 'V) =
        match find table key with
        | -1 ->
            let value = make key
            TryAdd_xx table key value |> ignore
            get_Item_x table key
        | i -> table.Slots.[i].Value

    let GetOrAdd_xx (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V) =
        TryAdd_xx table key value |> ignore
        get_Item_x table key

    let private addOrUpdate (table: Dictionary<'K, 'V>) (key: 'K) (add: unit -> 'V) (update: 'K -> 'V -> 'V) =
        let value =
            match find table key with
            | -1 -> add ()
            | i -> update key table.Slots.[i].Value

        set_Item_xx table key value
        value

    let AddOrUpdate_xff (table: Dictionary<'K, 'V>) (key: 'K) (add: 'K -> 'V) (update: 'K -> 'V -> 'V) =
        addOrUpdate table key (fun () -> add key) update

    let AddOrUpdate_xxf (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V) (update: 'K -> 'V -> 'V) =
        addOrUpdate table key (fun () -> value) update

    let TryRemove_xx (table: Dictionary<'K, 'V>) (key: 'K) (removed: 'V ref) =
        match find table key with
        | -1 ->
            removed.Value <- Unchecked.defaultof<'V>
            false
        | i ->
            removed.Value <- table.Slots.[i].Value
            Remove_x table key |> ignore
            true

    let TryUpdate_xxx (table: Dictionary<'K, 'V>) (key: 'K) (value: 'V) (comparison: 'V) =
        match find table key with
        | i when i >= 0 && Unchecked.equals table.Slots.[i].Value comparison ->
            set_Item_xx table key value
            true
        | _ -> false

    let get_IsEmpty_ (table: Dictionary<'K, 'V>) = table.Filled = table.Freed

    let Clear_ (table: Dictionary<'K, 'V>) =
        table.Buckets <- Array.zeroCreate table.Buckets.Length
        table.Filled <- 0
        table.Free <- -1
        table.Freed <- 0

    let get_Count_ (table: Dictionary<'K, 'V>) = table.Filled - table.Freed

    let private collect (table: Dictionary<'K, 'V>) (take: Entry<'K, 'V> -> 'a) : 'a list =
        let mutable result = []

        for i in table.Filled - 1 .. -1 .. 0 do
            if table.Slots.[i].Used then result <- take table.Slots.[i] :: result

        result

    let items (table: Dictionary<'K, 'V>) = collect table (fun e -> { KeyValue.Key = e.Key; KeyValue.Value = e.Value })
    let get_Keys_ (table: Dictionary<'K, 'V>) = Sequences.ofList (collect table (fun e -> e.Key))
    let get_Values_ (table: Dictionary<'K, 'V>) = Sequences.ofList (collect table (fun e -> e.Value))

    /// `Dictionary(source)`: a copy, with the default comparer
    let New_x (source: Dictionary<'K, 'V>) : Dictionary<'K, 'V> =
        let table = New_i (get_Count_ source)

        for entry in items source do
            TryAdd_xx table entry.Key entry.Value |> ignore

        table

/// .NET's `ConditionalWeakTable`: values by the identity of their keys.  Nothing here is weak: an entry lives as long as
/// the table does
module ConditionalWeakTables =
    let New_ () : ConditionalWeakTable<'K, 'V> = { Entries = Dictionaries.New_e HashIdentity.Reference }
    let TryGetValue_xx (table: ConditionalWeakTable<'K, 'V>) (key: 'K) (value: 'V ref) = Dictionaries.TryGetValue_xx table.Entries key value
    let Add_xx (table: ConditionalWeakTable<'K, 'V>) (key: 'K) (value: 'V) = Dictionaries.Add_xx table.Entries key value
    let TryAdd_xx (table: ConditionalWeakTable<'K, 'V>) (key: 'K) (value: 'V) = Dictionaries.TryAdd_xx table.Entries key value
    let AddOrUpdate_xx (table: ConditionalWeakTable<'K, 'V>) (key: 'K) (value: 'V) = Dictionaries.set_Item_xx table.Entries key value
    let Remove_x (table: ConditionalWeakTable<'K, 'V>) (key: 'K) = Dictionaries.Remove_x table.Entries key
    let GetValue_xx (table: ConditionalWeakTable<'K, 'V>) (key: 'K) (make: 'K -> 'V) = Dictionaries.GetOrAdd_xf table.Entries key make
    let Clear_ (table: ConditionalWeakTable<'K, 'V>) = Dictionaries.Clear_ table.Entries
    let items (table: ConditionalWeakTable<'K, 'V>) = Dictionaries.items table.Entries

module HashSets =
    let New_ () : HashSet<'T> = { Table = Dictionaries.New_ () }
    let New_e (comparer: System.Collections.Generic.IEqualityComparer<'T>) : HashSet<'T> = { Table = Dictionaries.New_e comparer }

    let Add_x (set: HashSet<'T>) (item: 'T) = Dictionaries.TryAdd_xx set.Table item ()
    let Contains_x (set: HashSet<'T>) (item: 'T) = Dictionaries.ContainsKey_x set.Table item
    let Remove_x (set: HashSet<'T>) (item: 'T) = Dictionaries.Remove_x set.Table item
    let Clear_ (set: HashSet<'T>) = Dictionaries.Clear_ set.Table
    let get_Count_ (set: HashSet<'T>) = Dictionaries.get_Count_ set.Table
    let items (set: HashSet<'T>) = ListModule.map (fun (e: KeyValue<'T, unit>) -> e.Key) (Dictionaries.items set.Table)

    let UnionWith_q (set: HashSet<'T>) (others: Sequence<'T>) =
        for item in Sequences.toArray others do
            Add_x set item |> ignore

    let private filled (set: HashSet<'T>) (items: Sequence<'T>) =
        UnionWith_q set items
        set

    let New_q (items: Sequence<'T>) : HashSet<'T> = filled (New_ ()) items

    let New_qe (items: Sequence<'T>) (comparer: System.Collections.Generic.IEqualityComparer<'T>) : HashSet<'T> =
        filled (New_e comparer) items

    // the set operations; `others` may name an element twice, and may be the set itself
    let ExceptWith_q (set: HashSet<'T>) (others: Sequence<'T>) =
        for item in Sequences.toArray others do
            Remove_x set item |> ignore

    let private like (set: HashSet<'T>) (others: Sequence<'T>) : HashSet<'T> =
        match set.Table.Comparer with
        | Some comparer -> New_qe others comparer
        | None -> New_q others

    let private within (set: HashSet<'T>) (other: HashSet<'T>) = ListModule.forall (Contains_x other) (items set)

    let IsSubsetOf_q (set: HashSet<'T>) (others: Sequence<'T>) = within set (like set others)

    let IsSupersetOf_q (set: HashSet<'T>) (others: Sequence<'T>) =
        ArrayModule.forall (Contains_x set) (Sequences.toArray others)

    let Overlaps_q (set: HashSet<'T>) (others: Sequence<'T>) =
        ArrayModule.exists (Contains_x set) (Sequences.toArray others)

    let SetEquals_q (set: HashSet<'T>) (others: Sequence<'T>) =
        let other = like set others
        get_Count_ set = get_Count_ other && within set other

    let IntersectWith_q (set: HashSet<'T>) (others: Sequence<'T>) =
        let other = like set others

        for item in items set do
            if not (Contains_x other item) then
                Remove_x set item |> ignore

module Queues =
    let New_ () : Queue<'T> = { Ring = Array.zeroCreate 4; Head = 0; Size = 0 }
    let New_i (capacity: int) : Queue<'T> = { Ring = Array.zeroCreate (if capacity > 4 then capacity else 4); Head = 0; Size = 0 }
    let private at (queue: Queue<'T>) (i: int) = (queue.Head + i) % queue.Ring.Length

    let Enqueue_x (queue: Queue<'T>) (item: 'T) =
        if queue.Size = queue.Ring.Length then
            let ring: 'T[] = Array.zeroCreate (queue.Size * 2)

            for i in 0 .. queue.Size - 1 do
                ring.[i] <- queue.Ring.[at queue i]

            queue.Ring <- ring
            queue.Head <- 0

        queue.Ring.[at queue queue.Size] <- item
        queue.Size <- queue.Size + 1

    let Peek_ (queue: Queue<'T>) =
        Guard.nonEmpty queue.Size "Queue empty."
        queue.Ring.[queue.Head]

    let Dequeue_ (queue: Queue<'T>) =
        let item = Peek_ queue
        queue.Head <- at queue 1
        queue.Size <- queue.Size - 1
        item

    let get_Count_ (queue: Queue<'T>) = queue.Size

    let Clear_ (queue: Queue<'T>) =
        queue.Head <- 0
        queue.Size <- 0

    let items (queue: Queue<'T>) : 'T list =
        let mutable result = []

        for i in queue.Size - 1 .. -1 .. 0 do
            result <- queue.Ring.[at queue i] :: result

        result

module LinkedListNodes =
    let New_x (value: 'T) = LinkedListNode<'T> value
    let get_Value_ (node: LinkedListNode<'T>) = node.Item
    let set_Value_x (node: LinkedListNode<'T>) (value: 'T) = node.Item <- value
    let get_Next_ (node: LinkedListNode<'T>) = node.After
    let get_Previous_ (node: LinkedListNode<'T>) = node.Before
    let get_List_ (node: LinkedListNode<'T>) = node.Owner

module LinkedLists =
    let private absent (node: LinkedListNode<'T>) = isNull (box node)

    /// `node` is in no list
    let private free (node: LinkedListNode<'T>) =
        if absent node then nullArg "node"
        if not (isNull (box node.Owner)) then invalidOp "The LinkedList node already belongs to a LinkedList."

    /// `node` is in `list`
    let private own (list: LinkedList<'T>) (node: LinkedListNode<'T>) =
        if absent node then nullArg "node"

        if not (obj.ReferenceEquals(node.Owner, list)) then
            invalidOp "The LinkedList node does not belong to current LinkedList."

    /// puts a free `node` between two neighbours, either of which may be none
    let private link (list: LinkedList<'T>) (before: LinkedListNode<'T>) (node: LinkedListNode<'T>) (after: LinkedListNode<'T>) =
        node.Before <- before
        node.After <- after
        node.Owner <- list

        if absent before then list.Head <- node else before.After <- node
        if absent after then list.Tail <- node else after.Before <- node
        list.Size <- list.Size + 1

    let private unlink (list: LinkedList<'T>) (node: LinkedListNode<'T>) =
        let before, after = node.Before, node.After
        if absent before then list.Head <- after else before.After <- after
        if absent after then list.Tail <- before else after.Before <- before
        node.Before <- Unchecked.defaultof<_>
        node.After <- Unchecked.defaultof<_>
        node.Owner <- Unchecked.defaultof<_>
        list.Size <- list.Size - 1

    let get_Count_ (list: LinkedList<'T>) = list.Size
    let get_First_ (list: LinkedList<'T>) = list.Head
    let get_Last_ (list: LinkedList<'T>) = list.Tail

    let AddFirst_n (list: LinkedList<'T>) (node: LinkedListNode<'T>) =
        free node
        link list Unchecked.defaultof<_> node list.Head

    let AddLast_n (list: LinkedList<'T>) (node: LinkedListNode<'T>) =
        free node
        link list list.Tail node Unchecked.defaultof<_>

    let AddBefore_nn (list: LinkedList<'T>) (next: LinkedListNode<'T>) (node: LinkedListNode<'T>) =
        own list next
        free node
        link list next.Before node next

    let AddAfter_nn (list: LinkedList<'T>) (previous: LinkedListNode<'T>) (node: LinkedListNode<'T>) =
        own list previous
        free node
        link list previous node previous.After

    /// the overloads that take a value make its node and give it back
    let private added (value: 'T) (add: LinkedListNode<'T> -> unit) =
        let node = LinkedListNode<'T> value
        add node
        node

    let AddFirst_x (list: LinkedList<'T>) (value: 'T) = added value (AddFirst_n list)
    let AddLast_x (list: LinkedList<'T>) (value: 'T) = added value (AddLast_n list)
    let AddBefore_nx (list: LinkedList<'T>) (next: LinkedListNode<'T>) (value: 'T) = added value (AddBefore_nn list next)
    let AddAfter_nx (list: LinkedList<'T>) (previous: LinkedListNode<'T>) (value: 'T) = added value (AddAfter_nn list previous)

    let New_ () = LinkedList<'T>()

    let New_q (items: Sequence<'T>) =
        let list = LinkedList<'T>()

        for item in Sequences.toArray items do
            AddLast_x list item |> ignore

        list

    let private findFrom (start: LinkedListNode<'T>) (step: LinkedListNode<'T> -> LinkedListNode<'T>) (value: 'T) =
        let mutable node = start

        while not (absent node) && not (Unchecked.equals node.Item value) do
            node <- step node

        node

    let Find_x (list: LinkedList<'T>) (value: 'T) = findFrom list.Head (fun node -> node.After) value
    let FindLast_x (list: LinkedList<'T>) (value: 'T) = findFrom list.Tail (fun node -> node.Before) value
    let Contains_x (list: LinkedList<'T>) (value: 'T) = not (absent (Find_x list value))

    let Remove_n (list: LinkedList<'T>) (node: LinkedListNode<'T>) =
        own list node
        unlink list node

    let Remove_x (list: LinkedList<'T>) (value: 'T) =
        let node = Find_x list value

        if absent node then
            false
        else
            unlink list node
            true

    let private removeEnd (list: LinkedList<'T>) (node: LinkedListNode<'T>) =
        if absent node then invalidOp "The LinkedList is empty."
        unlink list node

    let RemoveFirst_ (list: LinkedList<'T>) = removeEnd list list.Head
    let RemoveLast_ (list: LinkedList<'T>) = removeEnd list list.Tail

    let Clear_ (list: LinkedList<'T>) =
        while list.Size > 0 do
            unlink list list.Head

    let items (list: LinkedList<'T>) : 'T list =
        let mutable node = list.Tail
        let mutable result = []

        while not (absent node) do
            result <- node.Item :: result
            node <- node.Before

        result

module Stacks =
    let New_ () : Stack<'T> = { Pile = ResizeArrays.New_ () }
    let Push_x (stack: Stack<'T>) (item: 'T) = ResizeArrays.Add_x stack.Pile item

    let Peek_ (stack: Stack<'T>) =
        Guard.nonEmpty stack.Pile.Count "Stack empty."
        stack.Pile.Items.[stack.Pile.Count - 1]

    let Pop_ (stack: Stack<'T>) =
        let item = Peek_ stack
        stack.Pile.Count <- stack.Pile.Count - 1
        item

    let get_Count_ (stack: Stack<'T>) = stack.Pile.Count
    let Clear_ (stack: Stack<'T>) = ResizeArrays.Clear_ stack.Pile
    /// from the top down
    let items (stack: Stack<'T>) = ListModule.rev (ResizeArrays.items stack.Pile)

module StringBuilders =
    let New_ () : StringBuilder = { Buffer = ResizeArrays.New_i 16 }
    let New_i (capacity: int) : StringBuilder = { Buffer = ResizeArrays.New_i capacity }

    let Append_s (builder: StringBuilder) (text: string) =
        if not (isNull text) then
            for i in 0 .. text.Length - 1 do
                ResizeArrays.Add_x builder.Buffer text.[i]

        builder

    let Append_c (builder: StringBuilder) (c: char) =
        ResizeArrays.Add_x builder.Buffer c
        builder

    let Append_x (builder: StringBuilder) (value: 'a) = Append_s builder (string value)
    let New_s (text: string) : StringBuilder = Append_s (New_ ()) text
    let New_si (text: string) (capacity: int) : StringBuilder = Append_s (New_i capacity) text
    let AppendLine_ (builder: StringBuilder) = Append_c builder '\n'
    let AppendLine_s (builder: StringBuilder) (text: string) = AppendLine_ (Append_s builder text)
    let get_Length_ (builder: StringBuilder) = builder.Buffer.Count

    let ToString_ (builder: StringBuilder) =
        Runtime.ofChars builder.Buffer.Items 0 builder.Buffer.Count

    let Clear_ (builder: StringBuilder) =
        ResizeArrays.Clear_ builder.Buffer
        builder

module Deferreds =
    let Create (make: unit -> 'T) : Deferred<'T> = { Done = None; Make = make }

    let get_Value_ (deferred: Deferred<'T>) =
        match deferred.Done with
        | Some value -> value
        | None ->
            let value = deferred.Make()
            deferred.Done <- Some value
            // as .NET does: what the factory captured is not needed again, and it may be what holds this
            deferred.Make <- Unchecked.defaultof<_>
            value

    let get_IsValueCreated_ (deferred: Deferred<'T>) = OptionModule.isSome deferred.Done
    let Force (deferred: Deferred<'T>) = get_Value_ deferred

/// there is one thread, so a value per thread is a value made when first asked for
module ThreadLocals =
    let New_f (make: System.Func<'T>) : Deferred<'T> = Deferreds.Create(fun () -> make.Invoke())
    let get_Value_ (local: Deferred<'T>) = Deferreds.get_Value_ local

    let set_Value_x (local: Deferred<'T>) (value: 'T) =
        local.Done <- Some value
        local.Make <- Unchecked.defaultof<_>

module Lazy =
    let Create (make: unit -> 'T) = Deferreds.Create make
    let Force (deferred: Deferred<'T>) = Deferreds.get_Value_ deferred

module ExtraTopLevelOperators =
    let async: AsyncBuilderOf = { Name = "async" }

    let set (items: Sequence<'T>) = SetModule.ofSeq items

    /// .NET's read-only dictionary; nothing here writes to it
    let dict (entries: Sequence<'K * 'V>) : Dictionary<'K, 'V> =
        let table: Dictionary<'K, 'V> = Dictionaries.New_ ()

        for key, value in Sequences.toList entries do
            Dictionaries.set_Item_xx table key value

        table

    let readOnlyDict (entries: Sequence<'K * 'V>) : Dictionary<'K, 'V> = dict entries

module LanguagePrimitives =
    let PhysicalEquality (a: 'T) (b: 'T) = System.Object.ReferenceEquals(box a, box b)
    let PhysicalHash (value: 'T) = Wasm.identityHash value

    let FastGenericComparer<'T when 'T: comparison> : System.Collections.Generic.IComparer<'T> = ComparisonIdentity.Structural<'T>

    let FastGenericEqualityComparer<'T when 'T: equality> : System.Collections.Generic.IEqualityComparer<'T> =
        HashIdentity.Structural<'T>
