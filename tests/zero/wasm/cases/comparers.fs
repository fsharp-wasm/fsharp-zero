/// Comparers: the ones F# offers, object expressions and classes, in dictionaries, sets and sorting
module Comparers

open System
open System.Collections.Generic

type Person = { Name: string; Age: int }

/// equal by length, whatever the letters
type ByLength() =
    interface IEqualityComparer<string> with
        member _.Equals(a, b) = String.length a = String.length b
        member _.GetHashCode a = a.Length

let caseless =
    { new IEqualityComparer<string> with
        member _.Equals(a, b) = a.ToLowerInvariant() = b.ToLowerInvariant()
        member _.GetHashCode a = hash (a.ToLowerInvariant()) }

let byAge =
    { new IComparer<Person> with
        member _.Compare(a, b) = compare a.Age b.Age }

let show (table: Dictionary<string, int>) =
    for KeyValue(k, v) in table do
        printf "%s=%d " k v

    printfn "(%d)" table.Count

let fill (table: Dictionary<string, int>) =
    for i, key in List.indexed [ "a"; "A"; "bb"; "cc"; "ddd"; "a" ] do
        table[key] <- i

    show table

[<EntryPoint>]
let main _ =
    fill (Dictionary<string, int>(HashIdentity.Structural))
    fill (Dictionary<string, int>(caseless))
    fill (Dictionary<string, int>(ByLength()))
    fill (Dictionary<string, int>(8, caseless))

    let set = HashSet<string>(caseless)
    printfn "%b %b %b %d" (set.Add "x") (set.Add "X") (set.Contains "x") set.Count

    let filled = HashSet<string>([ "p"; "P"; "q" ], caseless)
    printfn "%d" filled.Count

    let pairs = Dictionary<int * string, int>(HashIdentity.Structural)
    pairs[(1, "a")] <- 1
    pairs[(1, "a")] <- 2
    printfn "%d %d" pairs.Count pairs[(1, "a")]

    let modulo =
        HashIdentity.FromFunctions<int> (fun x -> x % 3) (fun a b -> a % 10 = b % 10)

    let digits = Dictionary<int, int>(modulo)

    for n in [ 1; 11; 4; 21; 2 ] do
        digits[n] <- n

    printfn "%d %d" digits.Count digits[31]

    let people =
        [| { Name = "c"; Age = 30 }; { Name = "a"; Age = 10 }; { Name = "b"; Age = 20 } |]

    Array.sortInPlaceWith (fun a b -> byAge.Compare(a, b)) people
    printfn "%s" (String.concat "" [ for p in people -> p.Name ])

    let order = LanguagePrimitives.FastGenericComparer<string>
    printfn "%d %d" (sign (order.Compare("a", "b"))) (sign (order.Compare("b", "b")))

    let structural = ComparisonIdentity.Structural<int * int>
    printfn "%d" (sign (structural.Compare((2, 1), (1, 9))))

    let reversed = ComparisonIdentity.FromFunction<int>(fun a b -> compare b a)
    printfn "%d" (sign (reversed.Compare(1, 2)))

    let numbers = ResizeArray [ 3; 1; 2 ]
    numbers.Sort reversed
    printfn "%A" (List.ofSeq numbers)
    0
