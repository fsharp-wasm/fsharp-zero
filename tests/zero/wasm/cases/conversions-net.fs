// the small functions of .NET the compiler itself calls: `Convert`, parsing, set operations, ordinal comparers

open System
open System.Collections.Generic
open System.Text

let attempt (f: unit -> string) =
    try f ()
    with
    | :? OverflowException -> "overflow"
    | :? ArgumentException -> "argument"

[<EntryPoint>]
let main _ =
    printfn "%d %d %d %d" (Convert.ToInt32 '0') (Convert.ToInt32 2.5) (Convert.ToInt32 3.5) (Convert.ToInt32 -2.5)
    printfn "%d %d %d %d" (Convert.ToByte 200) (Convert.ToInt16 -7L) (Convert.ToUInt32 7UL) (Convert.ToInt64 true)
    printfn "%s %s" (attempt (fun () -> string (Convert.ToByte 256))) (attempt (fun () -> string (Convert.ToUInt32 -1)))
    printfn "%c %b %b %g" (Convert.ToChar 65) (Convert.ToBoolean 0) (Convert.ToBoolean 5) (Convert.ToDouble 7)
    printfn "%d %d %g %d" (Convert.ToInt32 " 42 ") (Convert.ToInt32(null: string)) (Convert.ToDouble "2.5") (Convert.ToUInt16 "65535")
    printfn "%d %d %d" (Convert.ToUInt64("1011", 2)) (Convert.ToUInt64("777", 8)) (Convert.ToUInt64("0xfF", 16))
    printfn "%d %d %d" (Convert.ToInt32("FFFFFFFF", 16)) (Convert.ToByte("11111111", 2)) (Convert.ToInt32("-12", 10))
    printfn "%s" (attempt (fun () -> string (Convert.ToByte("100000000", 2))))

    for text in [ "True"; " false "; "TRUE\000"; "yes"; "" ] do
        printfn "%A" (Boolean.TryParse text)

    printfn "%A %A %A" (UInt16.TryParse "65535") (UInt16.TryParse "65536") (UInt16.TryParse "-1")

    let letters = [| 'a'; 'b'; 'c'; 'b' |]
    printfn "%d %d %d %d" (Array.IndexOf(letters, 'b')) (Array.IndexOf(letters, 'b', 2)) (Array.IndexOf(letters, 'a', 1, 3)) (Array.IndexOf([| 1; 2 |], 3))

    let path = "a.b+c"
    let copy = Array.create 7 '_'
    path.CopyTo(1, copy, 2, 3)
    printfn "%d %s %s" (path.LastIndexOfAny [| '.'; '+' |]) (String copy) (path.ToString())
    printfn "%s" (String.Join("|", "a, b, c".Split(", ", StringSplitOptions.None)))

    let builder = StringBuilder("seed", 100)
    printfn "%s" (builder.Append('!').ToString())

    let numbers = HashSet [ 1; 2; 3; 4 ]
    printfn "%b %b %b %b" (numbers.IsSubsetOf [ 1; 2; 3; 4; 5 ]) (numbers.IsSupersetOf [ 2; 2; 3 ]) (numbers.Overlaps [ 9; 4 ]) (numbers.SetEquals [ 4; 3; 2; 1; 1 ])
    numbers.ExceptWith [ 1; 9 ]
    numbers.IntersectWith [ 2; 4; 8 ]
    printfn "%s %s %s" (String.Join(",", Seq.sort numbers)) (String.Join(';', [ 1.5; 2.0 ])) (String.Join("+", seq { Some 1; None }))

    printfn "%A" (Set.intersectMany [ set [ 1; 2; 3 ]; set [ 2; 3; 4 ]; set [ 3; 2 ] ])

    let original = Dictionary(dict [ "one", 1; "two", 2 ])
    let copied = Dictionary original
    copied["three"] <- 3
    printfn "%d %d" original.Count copied.Count

    let insensitive = Dictionary<string, int>(StringComparer.OrdinalIgnoreCase)
    insensitive["Key"] <- 1
    insensitive["KEY"] <- 2
    printfn "%d %d" insensitive.Count insensitive["key"]

    let ordinal: IEqualityComparer<string> = StringComparer.Ordinal
    printfn "%b %b" (ordinal.Equals("a", "A")) (ordinal.Equals("a", "a"))

    let invariant = Globalization.CultureInfo.InvariantCulture
    printfn "%d" (Int64.Parse("at=42".AsSpan 3, provider = invariant))

    let descending = Comparer<int>.Create(fun a b -> compare b a)
    let sorted = ResizeArray [ 3; 1; 2 ]
    sorted.Sort descending
    printfn "%s %d" (String.Join(",", sorted)) (sign (descending.Compare(1, 2)))
    0
