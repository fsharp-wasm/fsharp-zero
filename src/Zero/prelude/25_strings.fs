/// FSharp.Core's `String` functions, its slices, and the members of .NET's `String` and `Char` that F# code uses.
/// A method of .NET is found as `Name_signature` (c char, s string, i int, a char[], S string[]).
/// Case mapping covers ASCII, Latin-1, Greek and Cyrillic; other letters are left as they are.
namespace FSharp.Zero.Prelude

module StringModule =
    let length (text: string) = if isNull text then 0 else text.Length
    let private chars (text: string) = if isNull text then Array.zeroCreate<char> 0 else Wasm.asChars text

    let concat (separator: string) (strings: Sequence<string>) =
        let parts = Sequences.toArray strings

        if parts.Length = 0 then
            ""
        else
            Runtime.concatAll (
                ArrayModule.init (2 * parts.Length - 1) (fun i -> if i % 2 = 0 then parts.[i / 2] else separator)
            )

    let init (count: int) (f: int -> string) =
        if count < 0 then invalidArg "count" "The input must be non-negative."
        Runtime.concatAll (ArrayModule.init count f)

    let replicate (count: int) (text: string) = init count (fun _ -> text)

    let map (f: char -> char) (text: string) =
        Wasm.asString (ArrayModule.map f (chars text))

    let mapi (f: int -> char -> char) (text: string) =
        Wasm.asString (ArrayModule.mapi f (chars text))

    let filter (f: char -> bool) (text: string) =
        Wasm.asString (ArrayModule.filter f (chars text))

    let collect (f: char -> string) (text: string) =
        Runtime.concatAll (ArrayModule.map f (chars text))

    let iter (f: char -> unit) (text: string) = ArrayModule.iter f (chars text)
    let iteri (f: int -> char -> unit) (text: string) = ArrayModule.iteri f (chars text)
    let exists (f: char -> bool) (text: string) = ArrayModule.exists f (chars text)
    let forall (f: char -> bool) (text: string) = ArrayModule.forall f (chars text)

/// A read-only span is the array it looks at: of a whole string without a copy, of a part of one a copy of that
/// part, which nothing can tell from a view, as neither changes
module Spans =
    let AsSpan_s (text: string) = if isNull text then Array.zeroCreate<char> 0 else Wasm.asChars text

    let AsSpan_si (text: string) (start: int) =
        if isNull text && start = 0 then Array.zeroCreate<char> 0 else Wasm.asChars (text.Substring start)

    let AsSpan_sii (text: string) (start: int) (length: int) =
        if isNull text && start = 0 && length = 0 then Array.zeroCreate<char> 0
        else Wasm.asChars (text.Substring(start, length))

    let get_Length_ (span: 'T[]) = span.Length
    let get_IsEmpty_ (span: 'T[]) = span.Length = 0

    let private matches (span: 'T[]) (other: 'T[]) =
        let mutable i = 0

        while i < other.Length && span[i] = other[i] do
            i <- i + 1

        i = other.Length

    let SequenceEqual_pp (span: 'T[]) (other: 'T[]) = span.Length = other.Length && matches span other
    let StartsWith_pp (span: 'T[]) (start: 'T[]) = start.Length <= span.Length && matches span start

    let IndexOf_px (span: 'T[]) (value: 'T) =
        let mutable i = 0

        while i < span.Length && span[i] <> value do
            i <- i + 1

        if i < span.Length then i else -1

    let IndexOfAnyExcept_px (span: 'T[]) (value: 'T) =
        let mutable i = 0

        while i < span.Length && span[i] = value do
            i <- i + 1

        if i < span.Length then i else -1

    let LastIndexOfAnyExcept_px (span: 'T[]) (value: 'T) =
        let mutable i = span.Length - 1

        while i >= 0 && span[i] = value do
            i <- i - 1

        i

module Chars =
    let IsDigit_c (c: char) = c >= '0' && c <= '9'
    let IsControl_c (c: char) = c < ' ' || (c >= '\u007f' && c <= '\u009f')
    let IsWhiteSpace_c (c: char) = c = ' ' || (c >= '\t' && c <= '\r') || c = '\u0085' || c = '\u00a0' || c = '\u2028' || c = '\u2029'

    let ToUpper_c (c: char) =
        let n = int c

        if (n >= 97 && n <= 122) || (n >= 224 && n <= 254 && n <> 247) || (n >= 945 && n <= 971 && n <> 962) || (n >= 1072 && n <= 1103) then
            char (n - 32)
        elif n = 962 then char 931
        elif n >= 1104 && n <= 1119 then char (n - 80)
        elif n = 255 then char 376
        else c

    let ToLower_c (c: char) =
        let n = int c

        if (n >= 65 && n <= 90) || (n >= 192 && n <= 222 && n <> 215) || (n >= 913 && n <= 939 && n <> 930) || (n >= 1040 && n <= 1071) then
            char (n + 32)
        elif n >= 1024 && n <= 1039 then char (n + 80)
        elif n = 376 then char 255
        else c

    let ToUpperInvariant_c (c: char) = ToUpper_c c
    let ToLowerInvariant_c (c: char) = ToLower_c c
    let IsUpper_c (c: char) = ToLower_c c <> c
    let IsLower_c (c: char) = ToUpper_c c <> c
    let IsLetter_c (c: char) = IsUpper_c c || IsLower_c c || c = 'ß' || c = 'ª' || c = 'º' || c = 'µ'
    let IsLetterOrDigit_c (c: char) = IsLetter_c c || IsDigit_c c

    // `Char.IsDigit(text, at)`
    let IsDigit_si (text: string) (at: int) = IsDigit_c text.[at]
    let IsWhiteSpace_si (text: string) (at: int) = IsWhiteSpace_c text.[at]
    let IsUpper_si (text: string) (at: int) = IsUpper_c text.[at]
    let IsLower_si (text: string) (at: int) = IsLower_c text.[at]
    let IsLetter_si (text: string) (at: int) = IsLetter_c text.[at]
    let IsLetterOrDigit_si (text: string) (at: int) = IsLetterOrDigit_c text.[at]

module Strings =
    let CompareOrdinal_ss (first: string) (second: string) = Runtime.compareStrings first second

    let private outOfRange (name: string) =
        invalidArg name "Index was out of range. Must be non-negative and less than the size of the collection."

    let Substring_ii (text: string) (start: int) (count: int) =
        if start < 0 || start > text.Length then outOfRange "startIndex"
        if count < 0 || count > text.Length - start then outOfRange "length"
        Runtime.substring text start count

    let Substring_i (text: string) (start: int) = Substring_ii text start (text.Length - start)

    let private matchesAt (text: string) (part: string) (at: int) =
        let mutable i = 0

        while i < part.Length && text.[at + i] = part.[i] do
            i <- i + 1

        i = part.Length

    let IndexOf_ci (text: string) (c: char) (from: int) =
        let mutable i = from

        while i < text.Length && text.[i] <> c do
            i <- i + 1

        if i < text.Length then i else -1

    let IndexOf_c (text: string) (c: char) = IndexOf_ci text c 0

    let IndexOf_si (text: string) (part: string) (from: int) =
        let mutable i = from
        let mutable found = -1

        while found < 0 && i <= text.Length - part.Length do
            if matchesAt text part i then found <- i
            i <- i + 1

        found

    let IndexOf_s (text: string) (part: string) = IndexOf_si text part 0

    let IndexOfAny_aii (text: string) (anyOf: char[]) (start: int) (count: int) =
        if start < 0 || count < 0 || count > text.Length - start then
            raise (System.ArgumentOutOfRangeException "startIndex")
        else
            let mutable at = start
            let mutable found = -1

            while found < 0 && at < start + count do
                if Array.contains text.[at] anyOf then
                    found <- at

                at <- at + 1

            found

    let IndexOfAny_ai (text: string) (anyOf: char[]) (start: int) =
        IndexOfAny_aii text anyOf start (text.Length - start)

    let IndexOfAny_a (text: string) (anyOf: char[]) = IndexOfAny_aii text anyOf 0 text.Length

    let LastIndexOf_c (text: string) (c: char) =
        let mutable i = text.Length - 1

        while i >= 0 && text.[i] <> c do
            i <- i - 1

        i

    let LastIndexOf_s (text: string) (part: string) =
        let mutable i = text.Length - part.Length

        while i >= 0 && not (matchesAt text part i) do
            i <- i - 1

        if i < 0 then -1 else i

    let Contains_s (text: string) (part: string) = IndexOf_s text part >= 0
    let Contains_c (text: string) (c: char) = IndexOf_c text c >= 0
    let StartsWith_s (text: string) (part: string) = part.Length <= text.Length && matchesAt text part 0

    let EndsWith_s (text: string) (part: string) =
        part.Length <= text.Length && matchesAt text part (text.Length - part.Length)

    // the odd comparisons ignore case; a culture's order is not there, so the others are ordinal
    let private folded (comparison: System.StringComparison) (text: string) =
        if int comparison % 2 = 1 then
            String.init text.Length (fun i -> string (System.Char.ToUpperInvariant text.[i]))
        else
            text

    let private foldedOrNull (comparison: System.StringComparison) (text: string) =
        if isNull text then text else folded comparison text

    let Compare_ssx (first: string) (second: string) (comparison: System.StringComparison) =
        Runtime.compareStrings (foldedOrNull comparison first) (foldedOrNull comparison second)

    /// `count` characters of each, or what is left of it
    let Compare_sisiix (first: string) (at: int) (second: string) (from: int) (count: int) (comparison: System.StringComparison) =
        let part (text: string) (start: int) =
            Substring_ii text start (min count (text.Length - start))

        Compare_ssx (part first at) (part second from) comparison

    let Equals_s (first: string) (second: string) = first = second
    let Equals_ss (first: string) (second: string) = first = second

    let Equals_sx (first: string) (second: string) (comparison: System.StringComparison) =
        Compare_ssx first second comparison = 0

    let Equals_ssx (first: string) (second: string) (comparison: System.StringComparison) =
        Compare_ssx first second comparison = 0

    // .NET's number differs from run to run, so no program depends on it
    let GetHashCode_ (text: string) = Runtime.hashString text

    let StartsWith_sx (text: string) (part: string) (comparison: System.StringComparison) =
        StartsWith_s (folded comparison text) (folded comparison part)

    let EndsWith_sx (text: string) (part: string) (comparison: System.StringComparison) =
        EndsWith_s (folded comparison text) (folded comparison part)

    // of `count` characters from `from` on: what is found has to fit into them
    let IndexOf_sii (text: string) (part: string) (from: int) (count: int) =
        IndexOf_si (text.Substring(0, from + count)) part from

    let IndexOf_cii (text: string) (c: char) (from: int) (count: int) =
        IndexOf_ci (text.Substring(0, from + count)) c from

    let IndexOf_sx (text: string) (part: string) (comparison: System.StringComparison) =
        IndexOf_s (folded comparison text) (folded comparison part)

    let IndexOf_six (text: string) (part: string) (from: int) (comparison: System.StringComparison) =
        IndexOf_si (folded comparison text) (folded comparison part) from

    let IndexOf_siix (text: string) (part: string) (from: int) (count: int) (comparison: System.StringComparison) =
        IndexOf_sii (folded comparison text) (folded comparison part) from count

    let Concat_q (parts: Sequence<string>) = StringModule.concat "" parts

    let StartsWith_c (text: string) (c: char) = text.Length > 0 && text.[0] = c
    let EndsWith_c (text: string) (c: char) = text.Length > 0 && text.[text.Length - 1] = c

    /// splits where `separatorAt` finds a separator, returning its length
    let private split (text: string) (separatorAt: int -> int) (removeEmpty: bool) : string[] =
        let mutable parts: string list = []
        let mutable start = 0
        let mutable i = 0

        let add (finish: int) =
            if not removeEmpty || finish > start then
                parts <- Runtime.substring text start (finish - start) :: parts

        while i < text.Length do
            let width = separatorAt i

            if width > 0 then
                add i
                i <- i + width
                start <- i
            else
                i <- i + 1

        add text.Length
        ListModule.toArray (ListModule.rev parts)

    let private isAnyOf (separators: char[]) (c: char) =
        if isNull separators || separators.Length = 0 then Chars.IsWhiteSpace_c c
        else ArrayModule.contains c separators

    let Split_a (text: string) (separators: char[]) =
        split text (fun i -> if isAnyOf separators text.[i] then 1 else 0) false

    /// options: 1 removes empty entries, 2 trims them (not supported)
    let Split_ai (text: string) (separators: char[]) (options: int) =
        split text (fun i -> if isAnyOf separators text.[i] then 1 else 0) (options % 2 = 1)

    let Split_c (text: string) (c: char) =
        split text (fun i -> if text.[i] = c then 1 else 0) false

    let Split_ci (text: string) (c: char) (options: int) =
        split text (fun i -> if text.[i] = c then 1 else 0) (options % 2 = 1)

    let Split_Si (text: string) (separators: string[]) (options: int) =
        let separatorAt i =
            match
                ArrayModule.tryFind
                    (fun (s: string) -> s.Length > 0 && i + s.Length <= text.Length && matchesAt text s i)
                    separators
            with
            | Some s -> s.Length
            | None -> 0

        split text separatorAt (options % 2 = 1)

    let private trim (text: string) (strip: char -> bool) (leading: bool) (trailing: bool) =
        let mutable first = 0
        let mutable last = text.Length - 1

        if leading then
            while first <= last && strip text.[first] do
                first <- first + 1

        if trailing then
            while last >= first && strip text.[last] do
                last <- last - 1

        Runtime.substring text first (last - first + 1)

    let Trim_ (text: string) = trim text Chars.IsWhiteSpace_c true true
    let TrimStart_ (text: string) = trim text Chars.IsWhiteSpace_c true false
    let TrimEnd_ (text: string) = trim text Chars.IsWhiteSpace_c false true
    let Trim_a (text: string) (set: char[]) = trim text (isAnyOf set) true true
    let TrimStart_a (text: string) (set: char[]) = trim text (isAnyOf set) true false
    let TrimEnd_a (text: string) (set: char[]) = trim text (isAnyOf set) false true
    let Trim_c (text: string) (c: char) = trim text (fun x -> x = c) true true
    let TrimStart_c (text: string) (c: char) = trim text (fun x -> x = c) true false
    let TrimEnd_c (text: string) (c: char) = trim text (fun x -> x = c) false true
    let ToUpper_ (text: string) = StringModule.map Chars.ToUpper_c text
    let ToLower_ (text: string) = StringModule.map Chars.ToLower_c text
    let ToUpperInvariant_ (text: string) = ToUpper_ text
    let ToLowerInvariant_ (text: string) = ToLower_ text
    let ToCharArray_ (text: string) = ArrayModule.copy (Wasm.asChars text)

    let Replace_cc (text: string) (before: char) (after: char) =
        StringModule.map (fun c -> if c = before then after else c) text

    let Replace_ss (text: string) (before: string) (after: string) =
        if before.Length = 0 then invalidArg "oldValue" "String cannot be of zero length."
        let pieces = split text (fun i -> if i + before.Length <= text.Length && matchesAt text before i then before.Length else 0) false
        StringModule.concat (if isNull after then "" else after) (Sequences.ofArray pieces)

    let PadLeft_ic (text: string) (width: int) (c: char) =
        Runtime.concat (Runtime.repeat c (width - text.Length)) text

    let PadRight_ic (text: string) (width: int) (c: char) =
        Runtime.concat text (Runtime.repeat c (width - text.Length))

    let PadLeft_i (text: string) (width: int) = PadLeft_ic text width ' '
    let PadRight_i (text: string) (width: int) = PadRight_ic text width ' '

    let Remove_ii (text: string) (start: int) (count: int) =
        if start < 0 || start > text.Length then outOfRange "startIndex"
        if count < 0 || count > text.Length - start then outOfRange "count"
        Runtime.concat (Runtime.substring text 0 start) (Substring_i text (start + count))

    let Remove_i (text: string) (start: int) = Remove_ii text start (text.Length - start)

    let Insert_is (text: string) (at: int) (part: string) =
        Runtime.concatAll [| Substring_ii text 0 at; part; Substring_i text at |]

    let Join_sS (separator: string) (values: string[]) = StringModule.concat separator (Sequences.ofArray values)
    let Join_sq (separator: string) (values: Sequence<string>) = StringModule.concat separator values
    let Join_cS (separator: char) (values: string[]) = Join_sS (Runtime.charToString separator) values
    let IsNullOrEmpty_s (text: string) = isNull text || text.Length = 0

    let IsNullOrWhiteSpace_s (text: string) =
        isNull text || StringModule.forall Chars.IsWhiteSpace_c text

    let New_ci (c: char) (count: int) = Runtime.repeat c count
    let New_a (chars: char[]) = Runtime.ofChars chars 0 chars.Length
    let New_aii (chars: char[]) (start: int) (count: int) = Runtime.ofChars chars start count

module OperatorIntrinsics =
    /// F# slices are clipped to what there is
    let private bounds (length: int) (start: int option) (finish: int option) =
        let first = match start with Some i when i > 0 -> i | _ -> 0
        let last = match finish with Some i when i < length - 1 -> i | _ -> length - 1
        first, (if last < first then 0 else last - first + 1)

    let GetStringSlice (source: string) (start: int option) (finish: int option) =
        let first, count = bounds (StringModule.length source) start finish
        if count = 0 then "" else Runtime.substring source first count

    let GetArraySlice (source: 'a[]) (start: int option) (finish: int option) =
        let first, count = bounds source.Length start finish
        ArrayModule.sub source first count

module Numbers =
    let private invalid (text: string) =
        failwith (Runtime.concatAll [| "The input string '"; text; "' was not in a correct format." |])

    // what a text stands for is the core library's business: `ParseHelpers` accepts what .NET accepts

    let parseInt32 (text: string) =
        if ParseHelpers.isWhole text false 32 then int (ParseHelpers.wholeValue text) else invalid text

    let parseInt64 (text: string) =
        if ParseHelpers.isWhole text false 64 then ParseHelpers.wholeValue text else invalid text

    let parseFloat (text: string) =
        if ParseHelpers.isNumber text then ParseHelpers.numberValue text else invalid text

/// the out parameter of the `TryParse` methods
module private Parsed =
    let into (value: 'T ref) (ok: bool) (parsed: unit -> 'T) =
        value.Value <- if ok then parsed () else Unchecked.defaultof<'T>
        ok

/// .NET's `NumberStyles`: what a text may carry besides digits.  The parsers here take white space, one leading sign
/// and, for a number, point, exponent and group separators; a style that asks for more (parentheses, currency, hex) is
/// refused rather than read differently than .NET would
module private Styles =
    let private isWhite (c: char) = c = ' ' || (c >= '\t' && c <= '\r')

    /// whether the text keeps within the style: what the style does not allow is not there
    let allows (text: string) (style: System.Globalization.NumberStyles) (supported: int) =
        let style = int style

        if style &&& ~~~supported <> 0 then
            raise (System.NotSupportedException "fsz does not parse with these NumberStyles.")

        let allowed bit = style &&& bit <> 0

        if isNull text || text.Length = 0 then
            false
        else
            let mutable first = 0

            while first < text.Length - 1 && isWhite text.[first] do
                first <- first + 1

            let mutable fits =
                (allowed 1 || not (isWhite text.[0]))
                && (allowed 2 || not (isWhite text.[text.Length - 1]))
                && (allowed 4 || (text.[first] <> '+' && text.[first] <> '-'))

            for c in text do
                if (c = '.' && not (allowed 32))
                   || (c = ',' && not (allowed 64))
                   || ((c = 'e' || c = 'E') && not (allowed 128)) then
                    fits <- false

            fits

    /// whether the text ends like `Infinity` or `NaN`, which no number in digits does
    let isWord (text: string) =
        not (isNull text)
        && (let trimmed = text.Trim()
            trimmed.Length > 0 && "yYnN".IndexOf(trimmed.[trimmed.Length - 1]) >= 0)

    /// white space and a leading sign
    let whole = 7
    /// and the decimal point, group separators and the exponent
    let number = 7 ||| 32 ||| 64 ||| 128

/// the static methods of the number types
module Int32s =
    let Parse_s (text: string) = Numbers.parseInt32 text

    let TryParse_si (text: string) (value: int ref) =
        Parsed.into value (ParseHelpers.isWhole text false 32) (fun () -> int (ParseHelpers.wholeValue text))

    let TryParse_sxi (text: string) (style: System.Globalization.NumberStyles) (value: int ref) =
        Parsed.into value (Styles.allows text style Styles.whole && ParseHelpers.isWhole text false 32) (fun () ->
            int (ParseHelpers.wholeValue text))

module Int64s =
    let Parse_s (text: string) = Numbers.parseInt64 text

    let TryParse_sx (text: string) (value: int64 ref) =
        Parsed.into value (ParseHelpers.isWhole text false 64) (fun () -> ParseHelpers.wholeValue text)

    let TryParse_sxx (text: string) (style: System.Globalization.NumberStyles) (value: int64 ref) =
        Parsed.into value (Styles.allows text style Styles.whole && ParseHelpers.isWhole text false 64) (fun () ->
            ParseHelpers.wholeValue text)

module Doubles =
    let Parse_s (text: string) = Numbers.parseFloat text

    let TryParse_sx (text: string) (value: float ref) =
        Parsed.into value (ParseHelpers.isNumber text) (fun () -> ParseHelpers.numberValue text)

    let TryParse_sxx (text: string) (style: System.Globalization.NumberStyles) (value: float ref) =
        // .NET knows the words for infinity and not-a-number whatever the style says
        let allowed = Styles.allows text style Styles.number || Styles.isWord text
        Parsed.into value (allowed && ParseHelpers.isNumber text) (fun () ->
            ParseHelpers.numberValue text)

    let IsNaN_x (x: float) = x <> x
    let IsInfinity_x (x: float) = x - x <> 0.0 && x = x
    let IsPositiveInfinity_x (x: float) = x = System.Double.PositiveInfinity
    let IsNegativeInfinity_x (x: float) = x = System.Double.NegativeInfinity
    let IsFinite_x (x: float) = x - x = 0.0

module Singles =
    let IsNaN_x (x: float32) = x <> x
    let IsInfinity_x (x: float32) = x - x <> 0.0f && x = x
    let IsPositiveInfinity_x (x: float32) = x = System.Single.PositiveInfinity
    let IsNegativeInfinity_x (x: float32) = x = System.Single.NegativeInfinity
    let IsFinite_x (x: float32) = x - x = 0.0f
