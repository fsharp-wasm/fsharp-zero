/// Values are declared here with other spellings of their types than the implementation infers
module Signatures.Shapes

[<NoEquality; NoComparison>]
type Entity = { Name: string }

/// the signature says `Ref`, the implementation infers `Entity`
type Ref = Entity

type Table<'T> = System.Collections.Generic.Dictionary<string, 'T>

val same: Ref -> Ref -> bool

val names: Ref list -> string

val pair: 'Item -> 'Item * int

val count: Table<'T> -> int

val fallback: int voption -> int

/// a class that the signature says no more of than its interfaces
[<Sealed>]
type Bag<'T> =
    interface System.Collections.Generic.IEnumerable<'T>
    interface System.Collections.IEnumerable

val bag: 'T list -> Bag<'T>

module Nested =
    val twice: Ref -> string
