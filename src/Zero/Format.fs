/// `printf` formats, read at compile time
module internal FSharp.Zero.Wasm.Format

open System
open System.Text.RegularExpressions

type Hole =
    {
        /// 1 '-', 2 '0', 4 '+', 8 ' '  (as the runtime library reads them)
        Flags: int
        Width: int
        Precision: int option
        /// the letter of the specifier; 'P' for a hole of an interpolated string without one
        Kind: char
        /// the .NET format of a hole of an interpolated string: `F2` in `{x:F2}`
        Net: string
    }

type Segment =
    | Text of string
    | Hole of Hole

let private specifier =
    Regex(@"%(?:%|(?<flags>[-0+ ]*)(?<width>\d+)?(?:\.(?<precision>\d+))?(?<kind>[a-zA-Z])(?<interpolated>(?<=P)\((?<net>[^)]*)\)|%P\(\))?)")

let private flag =
    function
    | '-' -> 1
    | '0' -> 2
    | '+' -> 4
    | _ -> 8

/// `None` for what is not compiled: `*` widths
let parse (format: string) : Segment list option =
    let segments = Collections.Generic.List<Segment>()
    let mutable at = 0
    let mutable supported = true

    let text (s: string) =
        if s.Length > 0 then
            // a `%` the pattern did not take is one this parser does not know
            supported <- supported && not (s.Contains '%')
            segments.Add(Text s)

    for m in specifier.Matches format do
        text (format.Substring(at, m.Index - at))
        at <- m.Index + m.Length

        if m.Value = "%%" then
            segments.Add(Text "%")
        else
            let number (name: string) =
                match m.Groups[name] with
                | g when g.Success -> Some(int g.Value)
                | _ -> None

            segments.Add(
                Hole
                    {
                        Flags = m.Groups["flags"].Value |> Seq.fold (fun acc c -> acc ||| flag c) 0
                        Width = defaultArg (number "width") 0
                        Precision = number "precision"
                        Kind = m.Groups["kind"].Value[0]
                        Net = m.Groups["net"].Value
                    }
            )

    text (format.Substring at)

    if supported then
        // neighbouring pieces of text are one
        List.foldBack
            (fun segment rest ->
                match segment, rest with
                | Text a, Text b :: rest -> Text(a + b) :: rest
                | _ -> segment :: rest)
            (List.ofSeq segments)
            []
        |> Some
    else
        None

let private item =
    Regex(@"\{\{|\}\}|\{(?<index>\d+)(?:,\s*(?<width>-?\d+))?(?::(?<format>[^{}]*))?\}|[{}]")

/// A composite format of .NET (`{0,-8:F2}`): its segments as for an interpolated string, and for each hole which
/// argument fills it.  `None` for one that .NET would refuse
let parseComposite (format: string) : (Segment list * int list) option =
    let segments = Collections.Generic.List<Segment>()
    let indices = Collections.Generic.List<int>()
    let pending = Text.StringBuilder()
    let mutable at = 0
    let mutable valid = true

    let flush () =
        if pending.Length > 0 then
            segments.Add(Text(string pending))
            pending.Clear() |> ignore

    for m in item.Matches format do
        pending.Append(format, at, m.Index - at) |> ignore
        at <- m.Index + m.Length

        match m.Value with
        | "{{" -> pending.Append '{' |> ignore
        | "}}" -> pending.Append '}' |> ignore
        | "{"
        | "}" -> valid <- false
        | _ ->
            flush ()

            let width =
                match m.Groups["width"] with
                | g when g.Success -> int g.Value
                | _ -> 0

            indices.Add(int m.Groups["index"].Value)

            segments.Add(
                Hole
                    {
                        Flags = if width < 0 then flag '-' else 0
                        Width = abs width
                        Precision = None
                        Kind = 'P'
                        Net = m.Groups["format"].Value
                    }
            )

    pending.Append(format.Substring at) |> ignore
    flush ()

    if valid then
        Some(List.ofSeq segments, List.ofSeq indices)
    else
        None

/// the hole each argument of a printer goes to, in order: `%a` takes two, a function and the value it writes
let taken (segments: Segment list) : Hole list =
    segments
    |> List.collect (function
        | Hole hole when hole.Kind = 'a' -> [ hole; hole ]
        | Hole hole -> [ hole ]
        | Text _ -> [])
