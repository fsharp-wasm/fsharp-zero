// Read-only spans over strings: of the whole text, of a part of it, and what code asks of them.
open System

let describe (s: string) (span: ReadOnlySpan<char>) =
    if span.SequenceEqual(s.AsSpan()) then "equal"
    elif span.StartsWith(s.AsSpan()) then "starts with"
    else "other"

[<EntryPoint>]
let main _ =
    let text = "->>>x"
    printfn "%s %s %s" (describe "ab" ("ab".AsSpan())) (describe "a" ("ab".AsSpan())) (describe "abc" ("ab".AsSpan()))
    let tail = text.AsSpan 1
    printfn "%d %d" tail.Length (tail.IndexOfAnyExcept '>')
    let middle = text.AsSpan(1, 3)
    printfn "%d %d %d" middle.Length (middle.IndexOfAnyExcept '>') (middle.LastIndexOfAnyExcept '-')
    printfn "%d %d %d" (text.AsSpan().IndexOf 'x') (text.AsSpan().IndexOf 'y') (text.AsSpan().LastIndexOfAnyExcept 'x')
    printfn "%b %b" (("".AsSpan()).IsEmpty) (tail.IsEmpty)
    // parts of a span, and what is skipped at its start
    let line = "  ) .?x+y"
    let rest = line.AsSpan().Slice 2
    printfn "%d %c %d %s" rest.Length rest[0] (rest.Slice(1, 3)).Length (String(rest.Slice(4).ToArray()))
    printfn "%d %d %d" (line.AsSpan().IndexOfAnyExcept(' ', ')')) (line.AsSpan(4).IndexOfAnyExcept(".?".AsSpan())) ("..".AsSpan().IndexOfAnyExcept(".?".AsSpan()))
    let trimmed = line.AsSpan().TrimStart(" )".AsSpan())
    printfn "%d %c %d" trimmed.Length trimmed[0] (line.AsSpan().TrimStart(' ')).Length
    let numbers = ReadOnlySpan [| 1; 1; 2; 3 |]
    printfn "%d %d %d" (numbers.TrimStart 1).Length (numbers.Slice(2).Length) numbers[3]
    let window = ReadOnlySpan([| 'a'; 'b'; 'c'; 'd' |], 1, 2)
    printfn "%d %s %s" window.Length (window.ToString()) (line.AsSpan(4, 3).ToString())

    for start, length in [ -1, 1; 0, 10; 9, 1 ] do
        try
            printfn "%d" (line.AsSpan().Slice(start, length)).Length
        with :? ArgumentOutOfRangeException -> printfn "out of range"
    0
