// What F# generates for a type that says nothing of its own: a struct is compared field by field, a class that
// only says how it is ordered is equal where `CompareTo` says 0

open System

#nowarn "343"

[<Struct>]
type Tag(n: int) =
    member _.N = n

[<Struct>]
type Pair =
    val left: int
    val right: string
    new(left, right) = { left = left; right = right }

type Ranked(rank: int) =
    interface IComparable with
        member _.CompareTo other =
            match other with
            | :? Ranked as r -> compare rank r.Rank
            | _ -> 1

    member _.Rank = rank

type Name(text: string, rank: int) =
    inherit Ranked(rank)
    member _.Text = text

    override _.Equals(other: obj) =
        match other with
        | :? Name as n -> n.Text = text
        | _ -> false

    override _.GetHashCode() = text.Length

type Scope =
    | Local
    | Named of Name

[<EntryPoint>]
let main _ =
    printfn "%b %b %b" (Tag 1 = Tag 1) (Tag 1 = Tag 2) (Pair(1, "a") = Pair(1, "a"))
    printfn "%d %d %b" (compare (Tag 1) (Tag 2)) (compare (Pair(1, "b")) (Pair(1, "a"))) (hash (Tag 3) = hash (Tag 3))
    printfn "%d %b" ([ Tag 1; Tag 2; Tag 1 ] |> List.distinct |> List.length) (List.contains (Pair(2, "b")) [ Pair(2, "b") ])

    let x, y = Ranked 1, Ranked 1
    printfn "%b %b %b" (x = y) (box x = box y) (x.Equals(box y))

    let a, b = Name("a", 2), Name("b", 1)
    printfn "%d %d %d %b" (compare a b) (compare b a) (compare a a) (a = b)
    printfn "%b %b" (a < b) (max a b = a)
    printfn "%s" ([ a; b; Name("c", 0) ] |> List.sort |> List.map (fun n -> n.Text) |> String.concat ",")
    printfn "%d %d %d" (compare (Named a) (Named b)) (compare Local (Named a)) (compare (Named a) (Named a))
    printfn "%d %d" (compare (1, a) (1, b)) ((a :> IComparable).CompareTo b)
    0
