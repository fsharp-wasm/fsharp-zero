module Signatures.Shapes

[<NoEquality; NoComparison>]
type Entity = { Name: string }

type Ref = Entity

type Table<'T> = System.Collections.Generic.Dictionary<string, 'T>

let same (a: Entity) (b: Entity) = a.Name = b.Name

let names (items: Entity list) =
    items |> List.map (fun e -> e.Name) |> String.concat ","

let pair (x: 'a) = x, 1

let count (table: System.Collections.Generic.Dictionary<string, 'T>) = table.Count

let fallback (value: ValueOption<int32>) = defaultValueArg value 7

[<Sealed>]
type Bag<'T>(items: 'T list) =
    interface System.Collections.Generic.IEnumerable<'T> with
        member _.GetEnumerator() : System.Collections.Generic.IEnumerator<'T> = (Seq.ofList items).GetEnumerator()

    interface System.Collections.IEnumerable with
        member _.GetEnumerator() : System.Collections.IEnumerator =
            (Seq.ofList items).GetEnumerator() :> System.Collections.IEnumerator

let bag items = Bag items

module Nested =
    let twice (e: Entity) = e.Name + e.Name
