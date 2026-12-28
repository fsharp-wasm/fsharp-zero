// what `System.Char` says about every character of the basic multilingual plane, against .NET

open System
open System.Globalization

let kinds: (char -> bool) list =
    [ Char.IsLetter; Char.IsDigit; Char.IsNumber; Char.IsUpper; Char.IsLower; Char.IsLetterOrDigit; Char.IsWhiteSpace
      Char.IsSeparator; Char.IsControl; Char.IsPunctuation; Char.IsSymbol; Char.IsSurrogate; Char.IsHighSurrogate; Char.IsLowSurrogate ]

[<EntryPoint>]
let main _ =
    let counts = Array.zeroCreate<int> kinds.Length
    let categories = Array.zeroCreate<int> 30
    let mutable upper = 0
    let mutable lower = 0

    for code in 0 .. 0xFFFF do
        let c = char code
        let kind = int (Char.GetUnicodeCategory c)
        categories[kind] <- categories[kind] + 1
        kinds |> List.iteri (fun i is -> if is c then counts[i] <- counts[i] + code % 251 + 1)
        upper <- upper * 31 + int (Char.ToUpperInvariant c)
        lower <- lower * 31 + int (Char.ToLower c)

    printfn "%s" (counts |> Array.map string |> String.concat " ")
    printfn "%s" (categories |> Array.map string |> String.concat " ")
    printfn "%d %d" upper lower
    printfn "%s %s" ("Straße ǅ ĳ ŀ ω Ω И é".ToUpper()) ("ÄÖÜ İ ǈ Σ ΑΒΓ".ToLower())
    printfn "%b %b" (String.Equals("ÉCOLE", "école", StringComparison.OrdinalIgnoreCase)) (Char.IsSurrogatePair('\ud83d', '\ude00'))

    match Char.GetUnicodeCategory 'A', Char.GetUnicodeCategory '7' with
    | UnicodeCategory.UppercaseLetter, UnicodeCategory.DecimalDigitNumber -> printfn "A is a letter, 7 a digit"
    | other -> printfn "%d %d" (int (fst other)) (int (snd other))

    printfn "%s %d" (Char.ToString 'x') ("  x　".Trim().Length)
    0
