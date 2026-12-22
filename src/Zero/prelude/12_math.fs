/// The elementary functions, which WebAssembly has no instructions for.  Ported from fdlibm 5.3 (errors below one
/// unit in the last place), except `sinh`, `cosh`, `tanh`, `log2` and the argument reduction of the trigonometry:
///
/// Copyright (C) 1993 by Sun Microsystems, Inc. All rights reserved.
/// Developed at SunSoft, a Sun Microsystems, Inc. business. Permission to use, copy, modify, and distribute this
/// software is freely granted, provided that this notice is preserved.
module FSharp.Zero.Prelude.Math

open FSharp.Zero.Prelude

// ── the words of a double ─────────────────────────────────────────────────────

let private high (x: float) : int = int (Wasm.float64Bits x >>> 32)
let private low (x: float) : int = int (Wasm.float64Bits x)
let private words (hi: int) (lo: int) : float = Wasm.float64OfBits ((int64 hi <<< 32) ||| (int64 lo &&& 0xffffffffL))
let private withHigh (hi: int) (x: float) : float = words hi (low x)
/// the upper half of the mantissa only, so that products of such values are exact
let private truncated (x: float) : float = words (high x) 0

let private infinity () : float = words 0x7ff00000 0
let private nan () : float = words 0x7ff80000 0
let private isNaN (x: float) = x <> x
let private magnitude (x: float) : float = words (high x &&& 0x7fffffff) (low x)

/// 2^n for n in the range of the normal numbers
let private power2 (n: int) : float = words ((n + 1023) <<< 20) 0

let private scaleBy (x: float) (n: int) : float =
    if n < -1022 then x * power2 (n + 1000) * power2 -1000
    elif n > 1023 then x * power2 1023 * power2 (n - 1023)
    else x * power2 n

/// `x % y` of IEEE 754 doubles, exactly: every subtraction is of numbers within a factor of two
let Fmod (x: float) (y: float) : float =
    if isNaN x || isNaN y || y = 0.0 || magnitude x = infinity () then
        nan ()
    else
        let divisor = magnitude y
        let mutable rest = magnitude x

        if rest < divisor then
            x
        else
            let mutable step = divisor

            while step <= rest * 0.5 do
                step <- step * 2.0

            while step >= divisor do
                if rest >= step then
                    rest <- rest - step

                step <- step * 0.5

            if high x < 0 then -rest else rest

// ── exponential and logarithms ────────────────────────────────────────────────

/// e^t - 1 for the reduced argument: the rational part shared by `Exp` and `Pow`
let private expPoly (t: float) : float =
    let s = t * t

    t
    - s
      * (1.66666666666666019037e-01
         + s
           * (-2.77777777770154933991e-03
              + s * (6.61375632143793436117e-05 + s * (-1.65339022054652515390e-06 + s * 4.13813679705723846039e-08))))

let Exp (x: float) : float =
    if isNaN x then x
    elif x > 7.09782712893383973877e+02 then infinity ()
    elif x < -7.45133219101941108420e+02 then 0.0
    elif magnitude x < 3.7252902984619140625e-09 then 1.0 + x
    else
        let k = int (1.44269504088896338700e+00 * x + (if x < 0.0 then -0.5 else 0.5))
        let hi = x - float k * 6.93147180369123816490e-01
        let lo = float k * 1.90821492927058770002e-10
        let r = hi - lo
        let c = expPoly r

        if k = 0 then
            1.0 - ((r * c) / (c - 2.0) - r)
        else
            scaleBy (1.0 - ((lo - (r * c) / (2.0 - c)) - hi)) k

/// splits a positive number into 2^k and a mantissa in [sqrt(2)/2, sqrt(2))
[<Struct; NoEquality; NoComparison>]
type private Split = { Exponent: int; Mantissa: float }

let private split (x: float) : Split =
    let subnormal = high x < 0x00100000
    let x = if subnormal then x * 1.80143985094819840000e+16 else x
    let hx = high x
    let fraction = hx &&& 0x000fffff
    let up = (fraction + 0x95f64) &&& 0x100000

    {
        Exponent = (hx >>> 20) - 1023 + (up >>> 20) - (if subnormal then 54 else 0)
        Mantissa = withHigh (fraction ||| (up ^^^ 0x3ff00000)) x
    }

/// the logarithm of 1 + f for a mantissa 1 + f of `split`, as `f - (result of this)`
let private logTail (f: float) : float =
    let s = f / (2.0 + f)
    let z = s * s
    let w = z * z

    let even =
        w
        * (3.999999999940941908e-01
           + w * (2.222219843214978396e-01 + w * 1.531383769920937332e-01))

    let odd =
        z
        * (6.666666666666735130e-01
           + w
             * (2.857142874366239149e-01
                + w * (1.818357216161805012e-01 + w * 1.479819860511658591e-01)))

    let hfsq = 0.5 * f * f
    hfsq - s * (hfsq + odd + even)

let Log (x: float) : float =
    if isNaN x || x = infinity () then x
    elif x = 0.0 then -(infinity ())
    elif x < 0.0 then nan ()
    else
        let parts = split x
        let f = parts.Mantissa - 1.0
        let k = float parts.Exponent
        k * 6.93147180369123816490e-01 - ((logTail f - k * 1.90821492927058770002e-10) - f)

let Log10 (x: float) : float =
    if isNaN x || x = infinity () then x
    elif x = 0.0 then -(infinity ())
    elif x < 0.0 then nan ()
    else
        let subnormal = high x < 0x00100000
        let x = if subnormal then x * 1.80143985094819840000e+16 else x
        let k = (high x >>> 20) - 1023 - (if subnormal then 54 else 0)
        let negative = if k < 0 then 1 else 0
        let mantissa = withHigh ((high x &&& 0x000fffff) ||| ((0x3ff - negative) <<< 20)) x
        let y = float (k + negative)

        y * 3.69423907715893993930e-13 + 4.34294481903251816668e-01 * Log mantissa
        + y * 3.01029995663611771306e-01

let Log2 (x: float) : float =
    if isNaN x || x = infinity () || x <= 0.0 then
        Log x
    else
        let parts = split x
        float parts.Exponent + Log parts.Mantissa * 1.44269504088896338700e+00

let LogBase (x: float) (b: float) : float =
    if isNaN x then x
    elif isNaN b then b
    elif b = 1.0 then nan ()
    elif x <> 1.0 && (b = 0.0 || b = infinity ()) then nan ()
    else Log x / Log b

// ── powers ────────────────────────────────────────────────────────────────────

/// log2 of |x| in two parts, for x far from 1 and |y| moderate
let private log2Parts (ax: float) : struct (float * float) =
    let mutable ax = ax
    let mutable n = 0

    if high ax < 0x00100000 then
        ax <- ax * 9007199254740992.0
        n <- -53

    let mutable ix = high ax
    n <- n + (ix >>> 20) - 1023
    let fraction = ix &&& 0x000fffff
    ix <- fraction ||| 0x3ff00000

    // the interval of the mantissa: around 1 or around 1.5
    let k =
        if fraction <= 0x3988E then
            0
        elif fraction < 0xBB67A then
            1
        else
            n <- n + 1
            ix <- ix - 0x00100000
            0

    ax <- withHigh ix ax
    let centre = if k = 0 then 1.0 else 1.5
    let u = ax - centre
    let v = 1.0 / (ax + centre)
    let ss = u * v
    let sh = truncated ss
    let th = words (((ix >>> 1) ||| 0x20000000) + 0x00080000 + (k <<< 18)) 0
    let tl = ax - (th - centre)
    let sl = v * ((u - sh * th) - sh * tl)
    let s2 = ss * ss

    let r =
        s2
        * s2
        * (5.99999999999994648725e-01
           + s2
             * (4.28571428578550184252e-01
                + s2
                  * (3.33333329818377432918e-01
                     + s2
                       * (2.72728123808534006489e-01
                          + s2 * (2.30660745775561754067e-01 + s2 * 2.06975017800338417784e-01)))))
        + sl * (sh + ss)

    let s2 = sh * sh
    let th = truncated (3.0 + s2 + r)
    let tl = r - ((th - 3.0) - s2)
    let u = sh * th
    let v = sl * th + tl * ss
    let ph = truncated (u + v)
    let pl = v - (ph - u)
    let zh = 9.61796700954437255859e-01 * ph
    let dpH = if k = 0 then 0.0 else 5.84962487220764160156e-01
    let dpL = if k = 0 then 0.0 else 1.35003920212974897128e-08
    let zl = -7.02846165095275826516e-09 * ph + pl * 9.61796693925975554329e-01 + dpL
    let t = float n
    let t1 = truncated (((zh + zl) + dpH) + t)
    struct (t1, zl - (((t1 - t) - dpH) - zh))

/// 2^(ph + pl) for a result known to be in range
let private exp2Parts (ph: float) (pl: float) : float =
    let j = high (pl + ph)
    let i = j &&& 0x7fffffff
    let mutable ph = ph
    let mutable n = 0

    if i > 0x3fe00000 then
        let k = (i >>> 20) - 1023
        let m = j + (0x00100000 >>> (k + 1))
        let k = ((m &&& 0x7fffffff) >>> 20) - 1023
        let t = words (m &&& ~~~(0x000fffff >>> k)) 0
        n <- ((m &&& 0x000fffff) ||| 0x00100000) >>> (20 - k)

        if j < 0 then
            n <- -n

        ph <- ph - t

    let t = truncated (pl + ph)
    let u = t * 6.93147182464599609375e-01
    let v = (pl - (t - ph)) * 6.93147180559945286227e-01 + t * -1.90465429995776804525e-09
    let z = u + v
    let w = v - (z - u)
    let t1 = expPoly z
    let r = (z * t1) / (t1 - 2.0) - (w + z * w)
    let z = 1.0 - (r - z)
    let j = high z + (n <<< 20)
    if (j >>> 20) = 0 || j < 0 then scaleBy z n else withHigh j z

let Pow (x: float) (y: float) : float =
    if y = 0.0 || x = 1.0 then
        1.0
    elif isNaN x || isNaN y then
        nan ()
    else
        let ax = magnitude x
        let negative = high x < 0
        let integral = floor y = y
        let odd = integral && magnitude y < 9007199254740992.0 && floor (y * 0.5) * 2.0 <> y

        if magnitude y = infinity () then
            if ax = 1.0 then 1.0
            elif (ax > 1.0) = (y > 0.0) then infinity ()
            else 0.0
        elif y = 1.0 then x
        elif y = -1.0 then 1.0 / x
        elif y = 2.0 then x * x
        elif y = 0.5 && not negative then sqrt x
        elif ax = 0.0 || ax = infinity () || ax = 1.0 then
            let z = if y < 0.0 then 1.0 / ax else ax

            if not negative then z
            elif ax = 1.0 && not integral then nan ()
            elif odd then -z
            else z
        elif negative && not integral then
            nan ()
        else
            let sign = if negative && odd then -1.0 else 1.0
            let huge = magnitude y > 2147483648.0
            let farFromOne = high ax < 0x3fefffff || high ax > 0x3ff00000

            if huge && (farFromOne || magnitude y > 18446744073709551616.0) then
                sign * (if (high ax < 0x3ff00000) = (y < 0.0) then infinity () else 0.0)
            else
                let struct (t1, t2) =
                    if huge then
                        // x is within 2^-20 of one
                        let t = ax - 1.0
                        let w = (t * t) * (0.5 - t * (0.3333333333333333333333 - t * 0.25))
                        let u = 1.44269502162933349609e+00 * t
                        let v = t * 1.92596299112661746887e-08 - w * 1.44269504088896338700e+00
                        let t1 = truncated (u + v)
                        struct (t1, v - (t1 - u))
                    else
                        log2Parts ax

                // (y1 + y2) * (t1 + t2)
                let y1 = truncated y
                let pl = (y - y1) * t1 + y * t2
                let ph = y1 * t1
                let z = pl + ph

                if z > 1024.0 || (z = 1024.0 && pl + 8.0085662595372944372e-17 > z - ph) then sign * infinity ()
                elif z < -1075.0 || (z = -1075.0 && pl <= z - ph) then sign * 0.0
                else sign * exp2Parts ph pl

// ── trigonometry ──────────────────────────────────────────────────────────────

/// the bits of 2/pi, 24 at a time: enough for the largest double
let private twoOverPi () =
    [|
        0xA2F983; 0x6E4E44; 0x1529FC; 0x2757D1; 0xF534DD; 0xC0DB62; 0x95993C; 0x439041; 0xFE5163; 0xABDEBB
        0xC561B7; 0x246E3A; 0x424DD2; 0xE00649; 0x2EEA09; 0xD1921C; 0xFE1DEB; 0x1CB129; 0xA73EE8; 0x8235F5
        0x2EBB44; 0x84E99C; 0x7026B4; 0x5F7E41; 0x3991D6; 0x398353; 0x39F49C; 0x845F8B; 0xBDF928; 0x3B1FF8
        0x97FFDE; 0x05980F; 0xEF2F11; 0x8B5A0A; 0x6D1F6D; 0x367ECF; 0x27CB09; 0xB74F46; 0x3F669E; 0x5FEA2D
        0x7527BA; 0xC7EBE5; 0xF17B3D; 0x0739F7; 0x8A5292; 0xEA6BFB; 0x5FB11F; 0x8D5D08; 0x560330; 0x46FC7B
    |]

/// an argument as `quadrant * pi/2 + (head + tail)` with |head| <= pi/4
[<Struct; NoEquality; NoComparison>]
type private Reduced =
    {
        Quadrant: int
        Head: float
        Tail: float
    }

/// the product of two doubles as a rounded value and its error (Dekker)
let private product (a: float) (b: float) : struct (float * float) =
    let halves (v: float) =
        let c = 134217729.0 * v
        let hi = c - (c - v)
        struct (hi, v - hi)

    let p = a * b
    let struct (ah, al) = halves a
    let struct (bh, bl) = halves b
    struct (p, ((ah * bh - p) + ah * bl + al * bh) + al * bl)

/// Payne and Hanek: x * 2/pi modulo 4 from as many bits of 2/pi as the exponent of x calls for
let private reducePositive (x: float) : Reduced =
    let bits = Wasm.float64Bits x
    let mantissa = (bits &&& 0x000fffffffffffffL) ||| 0x0010000000000000L
    let e = int (bits >>> 52) - 1075
    let first = if e > 2 then (e - 2) / 24 else 0
    let table = twoOverPi ()

    // mantissa (three limbs) times eight limbs of 2/pi, in limbs of 24 bits
    let limbs = Array.zeroCreate<int> 12
    let mutable carry = 0L

    for k in 0 .. 11 do
        let mutable sum = carry

        for a in 0 .. 2 do
            let b = k - a

            if b >= 0 && b < 8 then
                sum <- sum + ((mantissa >>> (24 * a)) &&& 0xffffffL) * int64 table.[first + 7 - b]

        limbs.[k] <- int (sum &&& 0xffffffL)
        carry <- sum >>> 24

    /// the bits below the binary point of the product
    let point = 24 * (first + 8) - e

    /// 24 bits of the product from bit `from` on
    let window (from: int) =
        let index = from / 24
        let shift = from % 24
        let lowPart = limbs.[index] >>> shift
        let highPart = if shift = 0 then 0 else limbs.[index + 1] <<< (24 - shift)
        (lowPart ||| highPart) &&& 0xffffff

    let roundUp = window (point - 1) &&& 1
    let quadrant = ((window point &&& 3) + roundUp) &&& 3
    // a fraction of a half and above counts from the next quadrant: its bits, complemented, are the distance
    let mask = if roundUp = 1 then 0xffffff else 0
    let mutable head = 0.0
    let mutable tail = 0.0
    let mutable weight = 1.0

    for w in 1 .. 6 do
        weight <- weight * 5.9604644775390625e-08
        let v = float (window (point - 24 * w) ^^^ mask) * weight
        let sum = head + v
        tail <- tail + ((head - sum) + v)
        head <- sum

    if roundUp = 1 then
        head <- -head
        tail <- -tail

    let struct (p, error) = product head 1.57079632679489655800e+00
    let rest = error + (head * 6.12323399573676603587e-17 + tail * 1.57079632679489655800e+00)
    let y = p + rest

    {
        Quadrant = quadrant
        Head = y
        Tail = (p - y) + rest
    }

let private reduce (x: float) : Reduced =
    if magnitude x <= 7.85398163397448278999e-01 then
        { Quadrant = 0; Head = x; Tail = 0.0 }
    elif x > 0.0 then
        reducePositive x
    else
        let r = reducePositive (-x)

        {
            Quadrant = (4 - r.Quadrant) &&& 3
            Head = -r.Head
            Tail = -r.Tail
        }

let private sinKernel (x: float) (y: float) : float =
    let z = x * x
    let v = z * x

    let r =
        8.33333333332248946124e-03
        + z
          * (-1.98412698298579493134e-04
             + z * (2.75573137070700676789e-06 + z * (-2.50507602534068634195e-08 + z * 1.58969099521155010221e-10)))

    x - ((z * (0.5 * y - v * r) - y) - v * -1.66666666666666324348e-01)

let private cosKernel (x: float) (y: float) : float =
    let z = x * x

    let r =
        z
        * (4.16666666666666019037e-02
           + z
             * (-1.38888888888741095749e-03
                + z
                  * (2.48015872894767294178e-05
                     + z * (-2.75573143513906633035e-07 + z * (2.08757232129817482790e-09 + z * -1.13596475577881948265e-11)))))

    let ax = magnitude x

    if ax < 0.3 then
        1.0 - (0.5 * z - (z * r - x * y))
    else
        let quarter = if ax > 0.78125 then 0.28125 else words (high ax - 0x00200000) 0
        (1.0 - quarter) - ((0.5 * z - quarter) - (z * r - x * y))

/// tan of x + y, or with `invert` -1/tan of it
let private tanKernel (x: float) (y: float) (invert: bool) : float =
    let hx = high x
    let big = (hx &&& 0x7fffffff) >= 0x3FE59428
    let mutable x = x
    let mutable y = y

    if big then
        if hx < 0 then
            x <- -x
            y <- -y

        x <- (7.85398163397448278999e-01 - x) + (3.06161699786838301793e-17 - y)
        y <- 0.0

    let z = x * x
    let w = z * z

    let r =
        1.33333333333201242699e-01
        + w
          * (2.18694882948595424599e-02
             + w
               * (3.59207910759131235356e-03
                  + w
                    * (5.88041240820264096874e-04
                       + w * (7.81794442939557092300e-05 + w * -1.85586374855275456654e-05))))

    let v =
        z
        * (5.39682539762260521972e-02
           + w
             * (8.86323982359930005737e-03
                + w
                  * (1.45620945432529025516e-03
                     + w * (2.46463134818469906812e-04 + w * (7.14072491382608190305e-05 + w * 2.59073051863633712884e-05)))))

    let s = z * x
    let r = y + z * (s * (r + v) + y) + 3.33333333333334091986e-01 * s
    let w = x + r

    if big then
        let v = if invert then -1.0 else 1.0
        let sign = if hx < 0 then -1.0 else 1.0
        sign * (v - 2.0 * (x - (w * w / (w + v) - r)))
    elif not invert then
        w
    else
        // -1/(x+r), computed to the last bit
        let z = truncated w
        let v = r - (z - x)
        let a = -1.0 / w
        let t = truncated a
        t + a * ((1.0 + t * z) + t * v)

let private finite (x: float) = (high x &&& 0x7ff00000) <> 0x7ff00000

let private quadrantSine (r: Reduced) (quadrant: int) : float =
    match quadrant &&& 3 with
    | 0 -> sinKernel r.Head r.Tail
    | 1 -> cosKernel r.Head r.Tail
    | 2 -> -(sinKernel r.Head r.Tail)
    | _ -> -(cosKernel r.Head r.Tail)

let Sin (x: float) : float =
    if not (finite x) then nan ()
    elif magnitude x < 7.450580596923828125e-09 then x
    else
        let r = reduce x
        quadrantSine r r.Quadrant

let Cos (x: float) : float =
    if not (finite x) then
        nan ()
    else
        let r = reduce x
        quadrantSine r (r.Quadrant + 1)

let Tan (x: float) : float =
    if not (finite x) then nan ()
    elif magnitude x < 3.7252902984619140625e-09 then x
    else
        let r = reduce x
        tanKernel r.Head r.Tail (r.Quadrant &&& 1 = 1)

// ── inverse trigonometry ──────────────────────────────────────────────────────

let Atan (x: float) : float =
    let ix = high x &&& 0x7fffffff

    if isNaN x then
        x
    elif ix >= 0x44100000 then
        let half = 1.57079632679489655800e+00 + 6.12323399573676603587e-17
        if x > 0.0 then half else -half
    elif ix < 0x3e200000 then
        x
    else
        // the argument folded towards 0 by one of four angle subtractions
        let mutable t = x
        let mutable high' = 0.0
        let mutable low' = 0.0
        let folded = ix >= 0x3fdc0000

        if folded then
            let a = magnitude x

            if ix < 0x3fe60000 then
                high' <- 4.63647609000806093515e-01
                low' <- 2.26987774529616870924e-17
                t <- (2.0 * a - 1.0) / (2.0 + a)
            elif ix < 0x3ff30000 then
                high' <- 7.85398163397448278999e-01
                low' <- 3.06161699786838301793e-17
                t <- (a - 1.0) / (a + 1.0)
            elif ix < 0x40038000 then
                high' <- 9.82793723247329054082e-01
                low' <- 1.39033110312309984516e-17
                t <- (a - 1.5) / (1.0 + 1.5 * a)
            else
                high' <- 1.57079632679489655800e+00
                low' <- 6.12323399573676603587e-17
                t <- -1.0 / a

        let z = t * t
        let w = z * z

        let odd =
            z
            * (3.33333333333329318027e-01
               + w
                 * (1.42857142725034663711e-01
                    + w
                      * (9.09088713343650656196e-02
                         + w * (6.66107313738753120669e-02 + w * (4.97687799461593236017e-02 + w * 1.62858201153657823623e-02)))))

        let even =
            w
            * (-1.99999999998764832476e-01
               + w
                 * (-1.11111104054623557880e-01
                    + w
                      * (-7.69187620504482999495e-02
                         + w * (-5.83357013379057348645e-02 + w * -3.65315727442169155270e-02))))

        if not folded then
            t - t * (odd + even)
        else
            let angle = high' - ((t * (odd + even) - low') - t)
            if x < 0.0 then -angle else angle

let Atan2 (y: float) (x: float) : float =
    if isNaN x || isNaN y then
        nan ()
    elif x = 1.0 then
        Atan y
    else
        let pi = 3.1415926535897931160e+00
        let piLow = 1.2246467991473531772e-16
        let down = high y < 0
        let left = high x < 0
        let signed (a: float) = if down then -a else a

        if y = 0.0 then
            if left then signed pi else y
        elif x = 0.0 then
            signed (pi * 0.5)
        elif not (finite x) then
            if not (finite y) then signed (if left then 0.75 * pi else 0.25 * pi)
            else signed (if left then pi else 0.0)
        elif not (finite y) then
            signed (pi * 0.5)
        else
            // how many binary orders y is above x
            let orders = (high y &&& 0x7fffffff) - (high x &&& 0x7fffffff)
            let steep = orders > (60 <<< 20)
            let flat = left && orders < -(60 <<< 20)

            let z =
                if steep then pi * 0.5 + 0.5 * piLow
                elif flat then 0.0
                else Atan(magnitude (y / x))

            if not left then signed z
            elif down then (z - piLow) - pi
            else pi - (z - piLow)

/// the rational function of fdlibm's arcsine and arccosine
let private arcRatio (t: float) : float =
    let p =
        t
        * (1.66666666666666657415e-01
           + t
             * (-3.25565818622400915405e-01
                + t
                  * (2.01212532134862925881e-01
                     + t
                       * (-4.00555345006794114027e-02
                          + t * (7.91534994289814532176e-04 + t * 3.47933107596021167570e-05)))))

    let q =
        1.0
        + t
          * (-2.40339491173441421878e+00
             + t * (2.02094576023350569471e+00 + t * (-6.88283971605453293030e-01 + t * 7.70381505559019352791e-02)))

    p / q

let Asin (x: float) : float =
    let ax = magnitude x
    let halfHigh = 1.57079632679489655800e+00
    let halfLow = 6.12323399573676603587e-17

    if isNaN x || ax > 1.0 then
        nan ()
    elif ax = 1.0 then
        x * halfHigh + x * halfLow
    elif ax < 0.5 then
        if ax < 7.450580596923828125e-09 then x else x + x * arcRatio (x * x)
    else
        let t = (1.0 - ax) * 0.5
        let s = sqrt t
        let r = arcRatio t

        let angle =
            if ax >= 0.975 then
                halfHigh - (2.0 * (s + s * r) - halfLow)
            else
                let w = truncated s
                let c = (t - w * w) / (s + w)
                let quarter = 7.85398163397448278999e-01
                let p = 2.0 * s * r - (halfLow - 2.0 * c)
                let q = quarter - 2.0 * w
                quarter - (p - q)

        if x > 0.0 then angle else -angle

let Acos (x: float) : float =
    let ax = magnitude x
    let pi = 3.14159265358979311600e+00
    let halfHigh = 1.57079632679489655800e+00
    let halfLow = 6.12323399573676603587e-17

    if isNaN x || ax > 1.0 then
        nan ()
    elif ax = 1.0 then
        if x > 0.0 then 0.0 else pi + 2.0 * halfLow
    elif ax < 0.5 then
        halfHigh - (x - (halfLow - x * arcRatio (x * x)))
    else
        let z = (1.0 - ax) * 0.5
        let s = sqrt z

        if x < 0.0 then
            pi - 2.0 * (s + (arcRatio z * s - halfLow))
        else
            let df = truncated s
            let c = (z - df * df) / (s + df)
            2.0 * (df + (arcRatio z * s + c))

// ── hyperbolic ────────────────────────────────────────────────────────────────

let Sinh (x: float) : float =
    if isNaN x || x = 0.0 then
        x
    elif magnitude x < 0.5 then
        // the series, where the difference of the exponentials cancels
        let z = x * x
        let mutable term = x
        let mutable sum = 0.0

        for n in 0 .. 7 do
            sum <- sum + term
            term <- term * z / float ((2 * n + 2) * (2 * n + 3))

        sum
    elif magnitude x < 709.0 then
        (Exp x - Exp -x) * 0.5
    else
        let half = Exp(magnitude x * 0.5)
        let value = half * 0.5 * half
        if x > 0.0 then value else -value

let Cosh (x: float) : float =
    if isNaN x then
        x
    elif magnitude x < 709.0 then
        (Exp x + Exp -x) * 0.5
    else
        let half = Exp(magnitude x * 0.5)
        half * 0.5 * half

let Tanh (x: float) : float =
    if isNaN x then x
    elif magnitude x >= 20.0 then (if x > 0.0 then 1.0 else -1.0)
    elif magnitude x < 0.5 then Sinh x / Cosh x
    else
        let t = 1.0 - 2.0 / (Exp(2.0 * magnitude x) + 1.0)
        if x > 0.0 then t else -t

// ── rounding and signs ────────────────────────────────────────────────────────

/// .NET's `Math.Round(x, digits)`: half to even, in the scaled value
let RoundDigits (x: float) (digits: int) : float =
    if digits < 0 || digits > 15 then
        raise (System.ArgumentOutOfRangeException("digits", "Rounding digits must be between 0 and 15, inclusive."))
    elif magnitude x < 1e16 then
        let mutable scale = 1.0

        for _ in 1 .. digits do
            scale <- scale * 10.0

        Wasm.nearest (x * scale) / scale
    else
        x

let Sign (x: float) : int =
    if x > 0.0 then 1
    elif x < 0.0 then -1
    elif x = 0.0 then 0
    else failwith "Function does not accept floating point Not-a-Number values."
