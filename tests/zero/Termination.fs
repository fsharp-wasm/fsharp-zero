// Every `ok…` function is accepted, every `bad…` one is rejected; run.sh compares the compiler's errors with these names.
// Standard F# compiles this file without an error: the attribute is an ordinary one there.

namespace FSharp.Zero

open System

/// The function, and what it calls in its file, ends for every argument
[<AttributeUsage(AttributeTargets.Method ||| AttributeTargets.Property ||| AttributeTargets.Field)>]
type TerminatingAttribute() =
    inherit Attribute()

namespace Cases

open FSharp.Zero

type Nat =
    | Z
    | S of Nat

type Tree =
    | Leaf
    | Node of Tree * int * Tree

type Rose = Rose of int * Rose list

type Chain = { Next: Chain option }

type Cell =
    { mutable Rest: Cell option }

module Accepted =
    [<Terminating>]
    let rec okSum tree =
        match tree with
        | Leaf -> 0
        | Node(l, v, r) -> okSum l + v + okSum r

    [<Terminating>]
    let rec okLength acc =
        function
        | [] -> acc
        | _ :: rest -> okLength (acc + 1) rest

    [<Terminating>]
    let rec okEven n =
        match n with
        | Z -> true
        | S m -> isOdd m

    and isOdd n =
        match n with
        | Z -> false
        | S m -> okEven m

    // lexicographic: the first argument gets smaller, or it stays and the second does
    [<Terminating>]
    let rec okAckermann m n =
        match m, n with
        | Z, _ -> S n
        | S m', Z -> okAckermann m' (S Z)
        | S m', S n' -> okAckermann m' (okAckermann m n')

    // the arguments swap places on every round
    [<Terminating>]
    let rec okSwapped a b =
        match a with
        | [] -> b
        | x :: rest -> x :: okSwapped b rest

    [<Terminating>]
    let rec okTupled (tree, depth) =
        match tree with
        | Leaf -> depth
        | Node(l, _, _) -> okTupled (l, depth + 1)

    [<Terminating>]
    let rec okRecord chain =
        match chain.Next with
        | Some next -> okRecord next
        | None -> 0

    // the same part through either side of an or-pattern
    [<Terminating>]
    let rec okOrPattern tree =
        match tree with
        | Node(t, 0, _)
        | Node(_, _, t) -> okOrPattern t
        | Leaf -> 0

    [<Terminating>]
    let okLocal (xs: int list) =
        let rec go acc rest =
            match rest with
            | [] -> acc
            | x :: tail -> go (acc + x) tail

        go 0 xs

    // functions of other files, a helper passed as a value, and a counting loop end
    let private twice x = x * 2

    [<Terminating>]
    let okNoRecursion (xs: int list) =
        let mutable total = 0

        for i in 1 .. 10 do
            total <- total + i

        total + List.sum (List.map twice xs)

    type Walker() =
        [<Terminating>]
        member this.okDepth(tree: Tree) : int =
            match tree with
            | Leaf -> 0
            | Node(l, _, _) -> 1 + this.okDepth l

    // lists and strings end; an element of a list is a part of it
    [<Terminating>]
    let rec okRose (Rose(value, children)) : int =
        let mutable total = value

        for child in children do
            total <- total + okRose child

        total

    [<Terminating>]
    let okForString (text: string) =
        let mutable spaces = 0

        for c in text do
            if c = ' ' then
                spaces <- spaces + 1

        spaces

module Rejected =
    [<Terminating>]
    let rec badSame (x: int) : int = badSame x

    [<Terminating>]
    let rec badUnit () : int = badUnit ()

    // an int is not inductive: from a negative number this never ends
    [<Terminating>]
    let rec badCountDown n = if n = 0 then 0 else badCountDown (n - 1)

    [<Terminating>]
    let rec badGrow n =
        match n with
        | Z -> 0
        | S _ -> badGrow (S n)

    // a part of the argument, put back together
    [<Terminating>]
    let rec badRebuilt n =
        match n with
        | Z -> 0
        | S m -> badRebuilt (S m)

    [<Terminating>]
    let rec badSwapForEver a b =
        match a with
        | S _ -> badSwapForEver b a
        | Z -> 0

    [<Terminating>]
    let rec badPing n = pong n

    and pong n = badPing n

    [<Terminating>]
    let rec badThroughValue (Rose(_, children)) : int = children |> List.sumBy badThroughValue

    [<Terminating>]
    let rec badMutable cell =
        match cell.Rest with
        | Some next -> badMutable next
        | None -> 0

    [<Terminating>]
    let badWhile (n: int) =
        let mutable i = n

        while i <> 0 do
            i <- i - 1

        i

    let rec private spin (n: int) : int = spin n

    // the endless function is not marked, the caller is
    [<Terminating>]
    let badCalls n = spin n

    // one branch of the or-pattern gives a part, the other the whole
    [<Terminating>]
    let rec badOrPattern tree =
        match tree with
        | Node(_, 0, _) as t
        | Node(t, _, _) -> badOrPattern t
        | Leaf -> 0

    [<Terminating>]
    let badLocal (n: int) =
        let rec go k = go k
        go n

    type Spinner() =
        [<Terminating>]
        member this.badMethod(tree: Tree) : int = this.badMethod tree

    // a sequence need not end
    [<Terminating>]
    let badForSeq (items: int seq) =
        for item in items do
            ignore item

    // an array is mutable: what it holds is not known to be smaller
    [<Terminating>]
    let rec badForArray (items: obj array) : unit =
        for item in items do
            badForArray (unbox<obj array> item)
