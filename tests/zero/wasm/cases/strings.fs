module Strings

open System

[<EntryPoint>]
let main _ =
    let s = "  Hello, World!  "
    let t = s.Trim()
    printfn "[%s] [%s] [%s]" t (s.TrimStart()) (s.TrimEnd())
    printfn "%d %d %d %d" t.Length (t.IndexOf 'o') (t.LastIndexOf 'o') (t.IndexOf "World")
    printfn "%b %b %b %b" (t.Contains "lo, ") (t.StartsWith "Hel") (t.EndsWith "!") (t.Contains 'z')
    printfn "%s %s" (t.Substring 7) (t.Substring(0, 5))
    printfn "%s %s" (t.ToUpper()) (t.ToLower())
    printfn "%s %s" (t.Replace("l", "L")) (t.Replace('o', '0'))
    printfn "%A" ("a,b,,c".Split ',')
    printfn "%A" ("a, b;c".Split([| ','; ';'; ' ' |], StringSplitOptions.RemoveEmptyEntries))
    printfn "%s|%s" (String.Join(", ", [| "x"; "y" |])) (String.Join("-", [ "p"; "q"; "r" ]))
    printfn "%s %s %s" (String('=', 5)) (String [| 'a'; 'b' |]) (String.concat "+" [ "1"; "2"; "3" ])
    printfn "[%s] [%s]" ("42".PadLeft 6) ("42".PadRight(5, '.'))
    printfn "%b %b %b" (String.IsNullOrEmpty "") (String.IsNullOrWhiteSpace "  ") (String.IsNullOrEmpty "a")
    printfn "%s %s %s" t.[0..4] t.[7..] t.[..1]
    let letters = t |> String.filter Char.IsLetter
    printfn "%s %s" letters (letters |> String.map Char.ToUpper)
    printfn "%d %d" (t |> Seq.filter Char.IsUpper |> Seq.length) (String.length t)
    printfn "%b %b %b %c" (Char.IsDigit '7') (Char.IsWhiteSpace '\t') (Char.IsLetterOrDigit '_') (Char.ToLower 'Q')
    printfn "%d %d %d" (int "123") (Int32.Parse " -2147483648 ") (int64 "9000000000")
    printfn "%s" (s.Trim().Remove(5).Insert(0, ">> "))

    try
        printfn "%d" (int "12a")
    with e ->
        printfn "%s" e.Message

    let words = "the quick brown fox jumps over the lazy dog".Split ' '

    words
    |> Array.countBy id
    |> Array.filter (fun (_, n) -> n > 1)
    |> Array.iter (fun (w, n) -> printfn "%s x%d" w n)

    printfn "%s" (words |> Array.map (fun w -> string (Char.ToUpper w.[0]) + w.Substring 1) |> String.concat " ")
    printfn "%A" (Array.sortBy String.length words)
    printfn "%b %b %d" ("abc" < "abd") ("Zebra" = "zebra") (compare "b" "a")
    let xs = [| 1..10 |]
    printfn "%A %A %A" xs.[2..4] xs.[8..] (List.sum [ 1 .. 10 ])
    0
