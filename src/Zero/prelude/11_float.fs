/// Exact float to text, the way .NET prints it (the algorithm of fsharp-wasm's `FloatFormat`, as plain F#).
///
/// Both forms start from the exact decimal expansion of the double, one decimal digit per array element, least
/// significant first:  x = m * 2^e  becomes  m * 5^-e / 10^-e  (e < 0) or  m * 2^e.  The shortest form bounds the
/// interval that reads back as x by the expansions of the two midpoints to the neighbouring doubles.
module FSharp.Zero.Prelude.Float

open FSharp.Zero.Prelude

/// 2^1026 and 5^1076 * 2^55 both have fewer than 800 decimal digits
let private capacity = 832

/// multiplies the number at buf[off .. off+len) by k in place; the new length
let private multiply (buf: int[]) (off: int) (len: int) (k: int) : int =
    let mutable carry = 0

    for i in 0 .. len - 1 do
        let t = buf.[off + i] * k + carry
        buf.[off + i] <- t % 10
        carry <- t / 10

    let mutable n = len

    while carry > 0 do
        buf.[off + n] <- carry % 10
        carry <- carry / 10
        n <- n + 1

    n

/// writes the digits of 4 * mantissa + adjust (held as five 16 bit limbs); the digit count
let private load (buf: int[]) (off: int) (hi: int) (lo: int) (adjust: int) : int =
    let normal = if ((hi >>> 20) &&& 2047) = 0 then 0 else 1
    let mutable l0 = (lo &&& 65535) * 4 + adjust
    let mutable l1 = ((lo >>> 16) &&& 65535) * 4
    let mutable l2 = (hi &&& 65535) * 4
    let mutable l3 = (((hi >>> 16) &&& 15) + normal * 16) * 4
    l1 <- l1 + (l0 >>> 16)
    l0 <- l0 &&& 65535
    l2 <- l2 + (l1 >>> 16)
    l1 <- l1 &&& 65535
    l3 <- l3 + (l2 >>> 16)
    l2 <- l2 &&& 65535
    let mutable l4 = l3 >>> 16
    l3 <- l3 &&& 65535
    let mutable n = 0
    let mutable more = true

    while more do
        let a3 = (l4 % 10) * 65536 + l3
        let a2 = (a3 % 10) * 65536 + l2
        let a1 = (a2 % 10) * 65536 + l1
        let a0 = (a1 % 10) * 65536 + l0
        buf.[off + n] <- a0 % 10
        n <- n + 1
        l4 <- l4 / 10
        l3 <- a3 / 10
        l2 <- a2 / 10
        l1 <- a1 / 10
        l0 <- a0 / 10
        more <- (l0 ||| l1 ||| l2 ||| l3 ||| l4) <> 0

    n

/// the binary exponent of the mantissa's unit, less two for the factor 4 of `load`
let private exponent (hi: int) =
    let biased = (hi >>> 20) &&& 2047
    (if biased = 0 then 1 else biased) - 1077

/// multiplies by 2^e or 5^-e; the value is then  digits / 10^max(0, -e)
let private scale (buf: int[]) (off: int) (len: int) (hi: int) : int =
    let e = exponent hi
    let step = if e >= 0 then 15 else 6
    let big = if e >= 0 then 32768 else 15625
    let small = if e >= 0 then 2 else 5
    let mutable n = len
    let mutable r = if e >= 0 then e else -e

    while r >= step do
        n <- multiply buf off n big
        r <- r - step

    let mutable f = 1

    for _ in 1 .. r do
        f <- f * small

    if f > 1 then multiply buf off n f else n

/// the i-th digit from the top of a number right-aligned in `total` digits
let private digit (buf: int[]) (off: int) (len: int) (total: int) (i: int) : int =
    let index = total - 1 - i
    if index >= len || index < 0 then 0 else buf.[off + index]

/// the candidate (total + 1 digits, top first) against a number
let private against (candidate: int[]) (buf: int[]) (off: int) (len: int) (total: int) : int =
    let mutable result = 0
    let mutable i = 0

    while result = 0 && i <= total do
        let a = candidate.[i]
        let b = if i = 0 then 0 else digit buf off len total (i - 1)

        if a < b then result <- -1
        elif a > b then result <- 1

        i <- i + 1

    result

/// digits and the decimal exponent of the first of them
[<NoEquality; NoComparison>]
type Digits = { Exponent: int; Digits: int[] }

/// the exact expansion of x > 0
let private exact (hi: int) (lo: int) : Digits =
    let buf = Array.zeroCreate<int> capacity
    let n = scale buf 0 (load buf 0 hi lo 0) hi
    let e = exponent hi

    {
        Exponent = n - 1 - (if e < 0 then -e else 0)
        Digits = Array.init n (fun i -> buf.[n - 1 - i])
    }

/// the shortest digit string that reads back as x > 0 (`single`: the interval is that of a float32)
let private shortest (hi: int) (lo: int) (single: bool) : Digits =
    let biased = (hi >>> 20) &&& 2047
    let powerOfTwo = (hi &&& 1048575) = 0 && lo = 0
    // half the gap to a neighbour, in units of a quarter of the mantissa's last place
    let above = if single then 1073741824 else 2

    let below =
        if powerOfTwo && biased > (if single then 897 else 1) then
            (if single then -536870912 else -1)
        else
            (if single then -1073741824 else -2)

    let even = ((if single then lo >>> 29 else lo) &&& 1) = 0
    let buf = Array.zeroCreate<int> (3 * capacity)
    let nv = scale buf 0 (load buf 0 hi lo 0) hi
    let nl = scale buf capacity (load buf capacity hi lo below) hi
    let nh = scale buf (2 * capacity) (load buf (2 * capacity) hi lo above) hi
    let e = exponent hi
    let shift = if e < 0 then -e else 0
    let total = max nv (max nl nh)
    let first = total - nv
    let candidate = Array.zeroCreate<int> (total + 1)
    let mutable found = false
    let mutable p = 1

    while not found && p <= total - first do
        // the nearer of {down, up} to v first: the digit after the p-th decides, an exact tie goes to the even one
        let next = if first + p < total then digit buf 0 nv total (first + p) else 0
        let mutable rest = false

        for j in first + p + 1 .. total - 1 do
            if digit buf 0 nv total j <> 0 then rest <- true

        let previous = digit buf 0 nv total (first + p - 1)
        let nearerUp = next > 5 || (next = 5 && (rest || previous % 2 = 1))
        let mutable attempt = 0

        while not found && attempt < 2 do
            let up = (attempt = 0) = nearerUp

            // the candidate, top first, with a spare digit in front for a carry
            for j in 0 .. total - 1 do
                candidate.[j + 1] <- (if j >= first && j < first + p then digit buf 0 nv total j else 0)

            candidate.[0] <- 0

            if up then
                let mutable pos = first + p
                let mutable carry = true

                while carry && pos >= 0 do
                    let d = candidate.[pos] + 1

                    if d = 10 then
                        candidate.[pos] <- 0
                        pos <- pos - 1
                    else
                        candidate.[pos] <- d
                        carry <- false

            let low = against candidate buf capacity nl total
            let high = against candidate buf (2 * capacity) nh total
            found <- (low > 0 || (low = 0 && even)) && (high < 0 || (high = 0 && even))
            attempt <- attempt + 1

        if not found then p <- p + 1

    if not found then
        // not reached for a double: 17 digits always suffice
        exact hi lo
    else
        let carry = candidate.[first]
        let start = if carry = 1 then first else first + 1
        let mutable last = total

        while last > start && candidate.[last] = 0 do
            last <- last - 1

        {
            Exponent = nv - 1 - shift + carry
            Digits = Array.init (last - start + 1) (fun i -> candidate.[start + i])
        }

let private digitChar (d: int) = char (d + int '0')

let private text (digits: int[]) (start: int) (count: int) =
    Runtime.ofChars (Array.init count (fun i -> digitChar digits.[start + i])) 0 count

let private special (hi: int) (lo: int) =
    if (hi &&& 1048575) <> 0 || lo <> 0 then "NaN"
    elif hi < 0 then "-Infinity"
    else "Infinity"

/// `string x` and `x.ToString()`: the shortest digits, in fixed notation for 1e-4 <= |x| < 1e17 (a float32: < 1e9)
let private shortestText (x: float) (single: bool) : string =
    let bits = Wasm.float64Bits x
    let hi = int (bits >>> 32)
    let lo = int bits
    let sign = if hi < 0 then "-" else ""

    if ((hi >>> 20) &&& 2047) = 2047 then
        special hi lo
    elif (hi &&& 2147483647) = 0 && lo = 0 then
        Runtime.concat sign "0"
    else
        let d = shortest (hi &&& 2147483647) lo single
        let e = d.Exponent
        let n = d.Digits.Length

        if e >= -4 && e < (if single then 9 else 17) then
            if e < 0 then
                Runtime.concatAll [| sign; "0."; Runtime.repeat '0' (-e - 1); text d.Digits 0 n |]
            elif n <= e + 1 then
                Runtime.concatAll [| sign; text d.Digits 0 n; Runtime.repeat '0' (e + 1 - n) |]
            else
                Runtime.concatAll [| sign; text d.Digits 0 (e + 1); "."; text d.Digits (e + 1) (n - e - 1) |]
        else
            let size = if e < 0 then -e else e
            let exponent = Runtime.int64ToString (int64 size)

            Runtime.concatAll
                [|
                    sign
                    text d.Digits 0 1
                    (if n > 1 then "." else "")
                    text d.Digits 1 (n - 1)
                    (if e < 0 then "E-" else "E+")
                    (if size < 10 then "0" else "")
                    exponent
                |]

let floatToString (x: float) : string = shortestText x false
let singleToString (x: float) : string = shortestText x true

/// the first `count` digits of x, rounded half to even on the exact expansion
let private rounded (hi: int) (lo: int) (count: int) : Digits =
    let digits = Array.zeroCreate<int> count
    let mutable exponent = 0

    if (hi &&& 2147483647) <> 0 || lo <> 0 then
        let d = exact (hi &&& 2147483647) lo
        let n = d.Digits.Length
        exponent <- d.Exponent

        for i in 0 .. count - 1 do
            digits.[i] <- if i < n then d.Digits.[i] else 0

        let mutable roundUp = false

        if count < n then
            let next = d.Digits.[count]
            let mutable rest = false

            for j in count + 1 .. n - 1 do
                if d.Digits.[j] <> 0 then rest <- true

            roundUp <- next > 5 || (next = 5 && (rest || digits.[count - 1] % 2 = 1))

        let mutable i = count - 1

        while roundUp && i >= 0 do
            if digits.[i] = 9 then
                digits.[i] <- 0
                i <- i - 1
            else
                digits.[i] <- digits.[i] + 1
                roundUp <- false

        if roundUp then
            digits.[0] <- 1
            exponent <- exponent + 1

    { Exponent = exponent; Digits = digits }

/// `e+005`: the marker, the sign and at least `width` digits
let private exponentText (marker: string) (exponent: int) (width: int) : string =
    let size = if exponent < 0 then -exponent else exponent

    Runtime.concatAll
        [|
            marker
            (if exponent < 0 then "-" else "+")
            Runtime.formatDigits (int64 size) width
        |]

/// `%.Ne`: one digit, `precision` more after the point, and an exponent of at least three digits
let floatToExponent (x: float) (precision: int) (upper: bool) : string =
    let bits = Wasm.float64Bits x
    let hi = int (bits >>> 32)
    let lo = int bits

    if ((hi >>> 20) &&& 2047) = 2047 then
        special hi lo
    else
        let d = rounded hi lo (precision + 1)

        Runtime.concatAll
            [|
                (if hi < 0 then "-" else "")
                text d.Digits 0 1
                (if precision > 0 then "." else "")
                text d.Digits 1 precision
                exponentText (if upper then "E" else "e") d.Exponent 3
            |]

/// `%.Ng`: N significant digits without trailing zeros, with an exponent below 1e-5 and from 10^N on
let floatToPrecision (x: float) (precision: int) (upper: bool) : string =
    let bits = Wasm.float64Bits x
    let hi = int (bits >>> 32)
    let lo = int bits

    if ((hi >>> 20) &&& 2047) = 2047 then
        special hi lo
    else
        let d = rounded hi lo (if precision < 1 then 17 else precision)
        let e = d.Exponent
        let mutable n = d.Digits.Length

        while n > 1 && d.Digits.[n - 1] = 0 do
            n <- n - 1

        let sign = if hi < 0 then "-" else ""

        if e > -5 && e < d.Digits.Length then
            if e < 0 then
                Runtime.concatAll [| sign; "0."; Runtime.repeat '0' (-e - 1); text d.Digits 0 n |]
            elif n <= e + 1 then
                Runtime.concatAll [| sign; text d.Digits 0 (e + 1) |]
            else
                Runtime.concatAll [| sign; text d.Digits 0 (e + 1); "."; text d.Digits (e + 1) (n - e - 1) |]
        else
            Runtime.concatAll
                [|
                    sign
                    text d.Digits 0 1
                    (if n > 1 then "." else "")
                    text d.Digits 1 (n - 1)
                    exponentText (if upper then "E" else "e") e 2
                |]

/// `%.Nf`: exactly `precision` digits after the point, the exact expansion rounded half to even
let floatToFixed (x: float) (precision: int) : string =
    let bits = Wasm.float64Bits x
    let hi = int (bits >>> 32)
    let lo = int bits

    if ((hi >>> 20) &&& 2047) = 2047 then
        special hi lo
    else
        let isZero = (hi &&& 2147483647) = 0 && lo = 0

        let d =
            if isZero then
                { Exponent = 0; Digits = Array.zeroCreate<int> 0 }
            else
                exact (hi &&& 2147483647) lo

        let n = d.Digits.Length
        // round(|x| * 10^precision): its digits are the first k digits of x
        let k = d.Exponent + 1 + precision
        let length = if k > 0 then k + 1 else 1
        let m = Array.zeroCreate<int> length
        let mutable roundUp = false

        if not isZero then
            if k >= 0 && k < n then
                let next = d.Digits.[k]

                if next > 5 then
                    roundUp <- true
                elif next = 5 then
                    let mutable rest = false

                    for j in k + 1 .. n - 1 do
                        if d.Digits.[j] <> 0 then rest <- true

                    let previous = if k > 0 then d.Digits.[k - 1] else 0
                    roundUp <- rest || previous % 2 = 1

            for i in 0 .. k - 1 do
                m.[i + 1] <- (if i < n then d.Digits.[i] else 0)

        if roundUp then
            let mutable pos = length - 1
            let mutable carry = true

            while carry && pos >= 0 do
                let v = m.[pos] + 1

                if v = 10 then
                    m.[pos] <- 0
                    pos <- pos - 1
                else
                    m.[pos] <- v
                    carry <- false

        // the significant digits of m, but at least precision + 1 so that "0.00" keeps its zero
        let mutable first = 0

        while first < length - 1 && m.[first] = 0 do
            first <- first + 1

        let significant = length - first
        let total = max significant (precision + 1)
        let pad = total - significant
        let digits = Array.init total (fun i -> if i < pad then 0 else m.[first + i - pad])
        let whole = total - precision

        Runtime.concatAll
            [|
                (if hi < 0 then "-" else "")
                text digits 0 whole
                (if precision > 0 then "." else "")
                text digits whole precision
            |]
