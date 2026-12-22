/// The layout of `%A` for values that fit their lines: every line after the first of a part starts at its column.
module FSharp.Zero.Prelude.Pretty

open FSharp.Zero.Prelude

/// .NET shows at most this many elements of a sequence
let private shown = 100

let private indent (text: string) (column: int) : string =
    let mutable result = ""
    let mutable start = 0

    for i in 0 .. text.Length - 1 do
        if text.[i] = '\n' then
            result <- Runtime.concatAll [| result; Runtime.substring text start (i + 1 - start); Runtime.repeat ' ' column |]
            start <- i + 1

    if start = 0 then text
    else Runtime.concat result (Runtime.substring text start (text.Length - start))

let private lastLineLength (text: string) : int =
    let mutable n = 0

    while n < text.Length && text.[text.Length - 1 - n] <> '\n' do
        n <- n + 1

    n

/// opening, the items each starting where the previous one ends, closing
let sequence (opening: string) (separator: string) (items: string[]) (closing: string) : string =
    let mutable result = opening
    let mutable column = opening.Length

    for i in 0 .. items.Length - 1 do
        if i > 0 then
            result <- Runtime.concat result separator
            column <- column + separator.Length

        result <- Runtime.concat result (indent items.[i] column)
        column <- if lastLineLength result < result.Length then lastLineLength result else result.Length

    Runtime.concat result closing

/// `[a; b]`, `set [a; b]`, `map [(k, v)]`: a list after its opening
let bracketed (opening: string) (show: 'a -> string) (items: 'a list) : string =
    let texts = ListModule.map show (ListModule.truncate shown items)
    let texts = if ListModule.length items > shown then ListModule.append texts [ "..." ] else texts
    sequence opening "; " (ListModule.toArray texts) "]"

let list (show: 'a -> string) (items: 'a list) : string = bracketed "[" show items

let array (show: 'a -> string) (items: 'a[]) : string =
    let count = items.Length
    let size = if count > shown then shown + 1 else count
    sequence "[|" "; " (ArrayModule.init size (fun i -> if i = shown then "..." else show items.[i])) "|]"

/// .NET's `KeyValuePair`
let keyValue (key: string) (value: string) : string =
    sequence "[" ", " [| key; value |] "]"

// only as much of a sequence is computed as is shown
let seqLayout (show: 'a -> string) (items: Sequence<'a>) : string =
    bracketed "seq [" show (SeqModule.toList (SeqModule.truncate (shown + 1) items))

/// `{ Name = value`, one field a line
let record (names: string[]) (values: string[]) : string =
    let mutable result = "{ "

    for i in 0 .. names.Length - 1 do
        if i > 0 then result <- Runtime.concat result "\n  "
        let label = Runtime.concat names.[i] " = "
        result <- Runtime.concatAll [| result; label; indent values.[i] (label.Length + 2) |]

    Runtime.concat result " }"

/// a union case with one field
let applied (name: string) (argument: string) : string =
    Runtime.concatAll [| name; " "; indent argument (name.Length + 1) |]

let parenthesized (text: string) : string =
    Runtime.concatAll [| "("; indent text 1; ")" |]

let quoted (text: string) : string =
    if isNull text then "null" else Runtime.concatAll [| "\""; text; "\"" |]

let character (c: char) : string =
    Runtime.concatAll [| "'"; Runtime.charToString c; "'" |]

/// `%A` of a float, from its ten significant digits: `1.0`, `1e+20`, `nan`, `-infinity`
let number (text: string) (suffix: string) : string =
    if Runtime.equalStrings text "NaN" then "nan"
    elif Runtime.equalStrings text "Infinity" then "infinity"
    elif Runtime.equalStrings text "-Infinity" then "-infinity"
    else
        let mutable plain = true

        for c in text do
            if c = '.' || c = 'e' then plain <- false

        Runtime.concatAll [| text; (if plain then ".0" else ""); suffix |]
