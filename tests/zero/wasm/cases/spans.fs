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
    0
