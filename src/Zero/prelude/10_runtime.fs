/// What compiled programs call without naming it: strings, numbers, output, formats, exceptions.
module FSharp.Zero.Prelude.Runtime

let private orEmpty (text: string) = if isNull text then "" else text

let ofChars (chars: char[]) (start: int) (count: int) : string =
    let copy = Array.zeroCreate<char> count
    Wasm.copyChars chars start copy 0 count
    Wasm.asString copy

let substring (text: string) (start: int) (count: int) : string = ofChars (Wasm.asChars text) start count

let concatAll (parts: string[]) : string =
    let mutable total = 0

    for i in 0 .. parts.Length - 1 do
        total <- total + (orEmpty parts.[i]).Length

    let result = Array.zeroCreate<char> total
    let mutable at = 0

    for i in 0 .. parts.Length - 1 do
        let part = Wasm.asChars (orEmpty parts.[i])
        Wasm.copyChars part 0 result at part.Length
        at <- at + part.Length

    Wasm.asString result

let concat (first: string) (second: string) : string = concatAll [| first; second |]

/// The holes `{0}` of a text filled in one pass, `{{` and `}}` the braces themselves: composite formatting without
/// alignment and format, for a text that is only known when the program runs
let composite (template: string) (values: obj[]) : string =
    let parts = Array.zeroCreate<string> (template.Length + 1)
    let mutable count = 0
    let mutable plain = 0
    let mutable i = 0

    while i < template.Length do
        let c = template.[i]

        if c <> '{' && c <> '}' then
            i <- i + 1
        else
            parts.[count] <- substring template plain (i - plain)
            count <- count + 1

            if i + 1 < template.Length && template.[i + 1] = c then
                // of a doubled brace the second starts the next plain run
                plain <- i + 1
                i <- i + 2
            else
                let mutable index = 0
                let mutable j = i + 1

                while j < template.Length && template.[j] >= '0' && template.[j] <= '9' do
                    index <- index * 10 + (int template.[j] - int '0')
                    j <- j + 1

                if c = '}' || j = i + 1 || j >= template.Length || template.[j] <> '}' || index >= values.Length then
                    failwith "Input string was not in a correct format."

                parts.[count] <- string values.[index]
                count <- count + 1
                i <- j + 1
                plain <- i

    parts.[count] <- substring template plain (template.Length - plain)
    concatAll parts

let repeat (c: char) (count: int) : string =
    let chars = Array.zeroCreate<char> count

    for i in 0 .. count - 1 do
        chars.[i] <- c

    Wasm.asString chars

let charToString (c: char) : string =
    let chars = Array.zeroCreate<char> 1
    chars.[0] <- c
    Wasm.asString chars

let boolToString (value: bool) : string = if value then "True" else "False"

let equalStrings (first: string) (second: string) : bool =
    if isNull first || isNull second then
        isNull first && isNull second
    elif first.Length <> second.Length then
        false
    else
        let mutable i = 0

        while i < first.Length && first.[i] = second.[i] do
            i <- i + 1

        i = first.Length

/// ordinal, like `String.CompareOrdinal`: null before everything
let compareStrings (first: string) (second: string) : int =
    if isNull first then
        (if isNull second then 0 else -1)
    elif isNull second then
        1
    else
        let shorter = if first.Length < second.Length then first.Length else second.Length
        let mutable i = 0

        while i < shorter && first.[i] = second.[i] do
            i <- i + 1

        if i < shorter then int first.[i] - int second.[i] else first.Length - second.Length

// ── integers ─────────────────────────────────────────────────────────────────

/// digits are written from the end of a buffer that is used again for every number
let private scratch = Array.zeroCreate<char> 64

let private symbol (letters: int) (digit: int) : char =
    char (if digit < 10 then int '0' + digit else letters + digit - 10)

let digits (value: uint64) (radix: uint64) (upper: bool) : string =
    let letters = if upper then int 'A' else int 'a'
    let mutable at = 64
    let mutable wide = value

    // 64 bit division only while the number needs it
    while wide > 0xFFFFFFFFUL do
        at <- at - 1
        scratch.[at] <- symbol letters (int (wide % radix))
        wide <- wide / radix

    let divisor = uint32 radix
    let mutable narrow = uint32 wide
    let mutable more = true

    while more do
        at <- at - 1
        scratch.[at] <- symbol letters (int (narrow % divisor))
        narrow <- narrow / divisor
        more <- narrow <> 0u

    ofChars scratch at (64 - at)

let uint64ToString (value: uint64) : string = digits value 10UL false

/// `0L - MinValue` is MinValue again, and as an unsigned number that is exactly its magnitude
let private magnitude (value: int64) : uint64 = uint64 (if value < 0L then 0L - value else value)

let int64ToString (value: int64) : string =
    if value < 0L then concat "-" (uint64ToString (magnitude value)) else uint64ToString (magnitude value)

// ── output ───────────────────────────────────────────────────────────────────

/// the linear memory holds at least so many bytes
let reserve (bytes: int) : unit =
    let missing = bytes - Wasm.memorySize () * 65536

    if missing > 0 then
        Wasm.memoryGrow ((missing + 65535) / 65536) |> ignore

/// the UTF-8 bytes of a text, one after the other; half a surrogate pair is U+FFFD
let utf8 (text: string) (put: int -> unit) : unit =
    let mutable i = 0

    while i < text.Length do
        let mutable c = int text.[i]
        i <- i + 1

        if c >= 0xD800 && c <= 0xDBFF && i < text.Length && int text.[i] >= 0xDC00 && int text.[i] <= 0xDFFF then
            c <- 0x10000 + ((c - 0xD800) <<< 10) + (int text.[i] - 0xDC00)
            i <- i + 1
        elif c >= 0xD800 && c <= 0xDFFF then
            c <- 0xFFFD

        if c < 0x80 then
            put c
        elif c < 0x800 then
            put (0xC0 ||| (c >>> 6))
            put (0x80 ||| (c &&& 0x3F))
        elif c < 0x10000 then
            put (0xE0 ||| (c >>> 12))
            put (0x80 ||| ((c >>> 6) &&& 0x3F))
            put (0x80 ||| (c &&& 0x3F))
        else
            put (0xF0 ||| (c >>> 18))
            put (0x80 ||| ((c >>> 12) &&& 0x3F))
            put (0x80 ||| ((c >>> 6) &&& 0x3F))
            put (0x80 ||| (c &&& 0x3F))

let toMemory (at: int) (bytes: byte[]) : unit =
    reserve (at + bytes.Length)

    for i in 0 .. bytes.Length - 1 do
        Wasm.store8 (at + i) (int bytes.[i])

let fromMemory (at: int) (count: int) : byte[] =
    let bytes = Array.zeroCreate<byte> count

    for i in 0 .. count - 1 do
        bytes.[i] <- byte (Wasm.load8 (at + i))

    bytes

/// Writes the memory from `start` up to `finish` to a file; the error number, or 0.
/// Memory: [0] the iovec {pointer, length}, [8] the bytes written
let send (fd: int) (start: int) (finish: int) : int =
    let mutable sent = start
    let mutable errno = 0

    while errno = 0 && sent < finish do
        Wasm.store32 0 sent
        Wasm.store32 4 (finish - sent)
        errno <- Wasm.fdWrite fd 0 1 8

        if errno = 0 then
            sent <- sent + Wasm.load32 8

    errno

/// the text goes to [16..] as UTF-8
let write (fd: int) (text: string) : unit =
    reserve (16 + 3 * text.Length)
    let mutable at = 16

    utf8 text (fun b ->
        Wasm.store8 at b
        at <- at + 1)

    send fd 16 at |> ignore

let writeLine (fd: int) (text: string) : unit = write fd (concat text "\n")

/// one scalar of a value computed while the program is built (`[<Comptime>]`)
let comptimeScalar (value: int64) : unit = writeLine 1 (concat "\u0001" (int64ToString value))

/// nanoseconds of the monotonic clock: what `Stopwatch.GetTimestamp` counts, as .NET does on Linux
let timestamp () : int64 =
    reserve 136
    Wasm.clockTimeGet 1 1L 128 |> ignore
    int64 (uint32 (Wasm.load32 128)) ||| (int64 (Wasm.load32 132) <<< 32)

/// one subscription of WASI's `poll_oneoff` to the monotonic clock: 48 bytes at 16, its event at 64, their number at 96
let sleep (milliseconds: int64) : unit =
    if Wasm.memorySize () = 0 then
        Wasm.memoryGrow 1 |> ignore

    for i in 0..11 do
        Wasm.store32 (16 + 4 * i) 0

    let nanoseconds = milliseconds * 1000000L
    Wasm.store32 32 1
    Wasm.store32 40 (int nanoseconds)
    Wasm.store32 44 (int (nanoseconds >>> 32))
    Wasm.pollOneoff 16 64 1 96 |> ignore

// ── checked arithmetic (`open Checked`, and the sums of FSharp.Core) ──

let private overflow () : 'a = raise (System.OverflowException())

let checkedRange (value: int64) (low: int64) (high: int64) : int64 =
    if value < low || value > high then overflow () else value

let checkedMax (value: uint64) (high: uint64) : uint64 =
    if value > high then overflow () else value

/// strictly between the bounds, so that truncation stays inside the target; NaN is outside
let checkedFloat (value: float) (above: float) (below: float) : float =
    if value > above && value < below then value else overflow ()

let checkedAdd (a: int64) (b: int64) : int64 =
    let r = a + b
    if (a ^^^ r) &&& (b ^^^ r) < 0L then overflow () else r

let checkedSubtract (a: int64) (b: int64) : int64 =
    let r = a - b
    if (a ^^^ b) &&& (a ^^^ r) < 0L then overflow () else r

let checkedMultiply (a: int64) (b: int64) : int64 =
    if a = 0L then
        0L
    elif a = -1L && b = System.Int64.MinValue then
        overflow ()
    else
        let r = a * b
        if r / a <> b then overflow () else r

let checkedAddUnsigned (a: uint64) (b: uint64) : uint64 =
    let r = a + b
    if r < a then overflow () else r

let checkedSubtractUnsigned (a: uint64) (b: uint64) : uint64 =
    if a < b then overflow () else a - b

let checkedMultiplyUnsigned (a: uint64) (b: uint64) : uint64 =
    let r = a * b
    if a <> 0UL && r / a <> b then overflow () else r

// ── printf ───────────────────────────────────────────────────────────────────
// flags: 1 '-', 2 '0', 4 '+', 8 ' '

let pad (sign: string) (body: string) (flags: int) (width: int) : string =
    let fill = width - sign.Length - body.Length

    if fill <= 0 then concat sign body
    elif flags &&& 1 <> 0 then concatAll [| sign; body; repeat ' ' fill |]
    elif flags &&& 2 <> 0 then concatAll [| sign; repeat '0' fill; body |]
    else concatAll [| repeat ' ' fill; sign; body |]

let private signOf (negative: bool) (flags: int) =
    if negative then "-"
    elif flags &&& 4 <> 0 then "+"
    elif flags &&& 8 <> 0 then " "
    else ""

let formatSigned (value: int64) (flags: int) (width: int) : string =
    pad (signOf (value < 0L) flags) (uint64ToString (magnitude value)) flags width

let formatUnsigned (value: uint64) (flags: int) (width: int) : string =
    pad (signOf false flags) (uint64ToString value) flags width

let formatRadix (value: uint64) (radix: int) (upper: bool) (flags: int) (width: int) : string =
    pad "" (digits value (uint64 radix) upper) flags width

/// .NET's `D5`: at least that many digits
let formatDigits (value: int64) (count: int) : string =
    pad (if value < 0L then "-" else "") (uint64ToString (magnitude value)) 2 (if value < 0L then count + 1 else count)

/// text is never padded with zeros
let formatText (text: string) (flags: int) (width: int) : string = pad "" (orEmpty text) (flags &&& 1) width

/// a number that is already text, with its sign split off so that zeros go between the two
let formatNumber (text: string) (flags: int) (width: int) : string =
    let negative = text.Length > 0 && text.[0] = '-'
    let body = if negative then substring text 1 (text.Length - 1) else text
    let finite = body.Length > 0 && body.[0] >= '0' && body.[0] <= '9'
    // NaN and the infinities take neither zeros nor a `+`
    let flags = if finite then flags else flags &&& 1
    pad (signOf negative flags) body flags width

// ── exceptions ───────────────────────────────────────────────────────────────

let private exceptionName (kind: int) =
    match kind with
    | 1 -> "System.ArgumentException"
    | 2 -> "System.InvalidOperationException"
    | 3 -> "System.Collections.Generic.KeyNotFoundException"
    | 4 -> "System.ArgumentNullException"
    | 5 -> "System.DivideByZeroException"
    | 6 -> "System.InvalidCastException"
    | 7 -> "System.ArgumentOutOfRangeException"
    | 8 -> "System.NotSupportedException"
    | 9 -> "System.OverflowException"
    | 10 -> "System.NullReferenceException"
    | 11 -> "System.IndexOutOfRangeException"
    | 12 -> "System.ObjectDisposedException"
    | 13 -> "System.OperationCanceledException"
    | 14 -> "System.IO.IOException"
    | 15 -> "System.IO.FileNotFoundException"
    | 16 -> "System.IO.DirectoryNotFoundException"
    | 17 -> "System.UnauthorizedAccessException"
    | _ -> "System.Exception"

/// what .NET prints for an exception nobody caught, and its exit code on Unix
let unhandled (kind: int) (message: string) : unit =
    writeLine 2 (concatAll [| "Unhandled exception. "; exceptionName kind; ": "; message |])
    Wasm.abort ()

/// FNV-1a over the characters; .NET's string hash differs from run to run, so no program depends on the number
let hashString (text: string) : int =
    let mutable h = -2128831035

    if not (isNull text) then
        for i in 0 .. text.Length - 1 do
            h <- (h ^^^ int text.[i]) * 16777619

    h

// ── bytes ────────────────────────────────────────────────────────────────────

/// the `count` low bytes of a number, least significant first
let bytesOf (value: int64) (count: int) : byte[] =
    let bytes = Array.zeroCreate<byte> count

    for i in 0 .. count - 1 do
        bytes.[i] <- byte (value >>> (8 * i))

    bytes

/// the number whose `count` low bytes start at `at`, least significant first
let numberAt (bytes: byte[]) (at: int) (count: int) : int64 =
    if at < 0 || at >= bytes.Length then
        raise (
            System.ArgumentOutOfRangeException(
                "startIndex",
                "Index was out of range. Must be non-negative and less than the size of the collection."
            )
        )

    if count > bytes.Length - at then
        invalidArg "value" "The array starting from the specified index is not long enough to read a value of the specified type."

    let mutable value = 0L

    for i in count - 1 .. -1 .. 0 do
        value <- (value <<< 8) ||| int64 bytes.[at + i]

    value

/// as `BitConverter.ToString`: `0F-A0`
let hexOfBytes (bytes: byte[]) : string =
    if bytes.Length = 0 then
        ""
    else
        let digit (n: int) = char (if n < 10 then 48 + n else 55 + n)
        let chars = Array.zeroCreate<char> (3 * bytes.Length - 1)

        for i in 0 .. bytes.Length - 1 do
            chars.[3 * i] <- digit (int bytes.[i] >>> 4)
            chars.[3 * i + 1] <- digit (int bytes.[i] &&& 15)

            if i < bytes.Length - 1 then
                chars.[3 * i + 2] <- '-'

        Wasm.asString chars
