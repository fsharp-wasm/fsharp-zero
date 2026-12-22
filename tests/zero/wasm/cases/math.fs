module Math

open System

/// inputs on both sides of every interval of the implementations
let private inputs =
    [
        0.0; 1e-12; 0.1; 0.3; 0.49; 0.5; 0.7; 0.78; 0.8; 0.98; 1.0; 1.2; 2.0; 2.4; 3.0; 3.14159265358979323846
        4.0; 6.283185307179586; 7.5; 10.0; 22.0; 100.0; 355.0; 709.0; 1234.5678; 1e6; 1.647e6; 1e9; 1e22; 1e100; 1e300
    ]

/// ten significant digits, where the last bit of a platform's libm does not show
let private show (name: string) (x: float) = printfn "%s %.10e" name x

[<EntryPoint>]
let main _ =
    for x in inputs do
        for v in [ x; -x ] do
            printfn "x = %g" v
            show "sin" (sin v)
            show "cos" (cos v)
            show "tan" (tan v)
            show "atan" (atan v)
            show "exp" (exp v)
            show "log" (log v)
            show "log10" (log10 v)
            show "asin" (asin v)
            show "acos" (acos v)
            show "sinh" (Math.Sinh v)
            show "cosh" (Math.Cosh v)
            show "tanh" (tanh v)
            show "atan2" (atan2 v 3.0)
            show "log2" (Math.Log2 v)

    for b in [ -8.0; -2.5; -1.0; 0.0; 0.5; 1.0; 1.0000001; 1.5; 2.0; 10.0; 1e200; infinity ] do
        for e in [ -1000.5; -3.0; -0.5; 0.0; 0.5; 1.0; 2.0; 3.0; 3.5; 17.0; 1100.0; 3e10; infinity; -infinity ] do
            printfn "%g ** %g = %.10e" b e (b ** e)

    // exact functions: every digit has to agree
    for x in [ -7.5; -2.5; -1.5; -0.5; 0.5; 1.5; 2.5; 3.4999; 1e16; 123.456 ] do
        printfn
            "%g %g %g %g %g %d %g %g %g"
            (round x)
            (floor x)
            (ceil x)
            (truncate x)
            (abs x)
            (sign x)
            (x % 2.0)
            (Math.Round(x, 1))
            (sqrt (abs x))

    printfn "%d %d %d %d" (sign -5) (sign 0L) (Math.Sign 7) (Math.Abs -3)
    printfn "%d %g %d %g" (Math.Max(3, 9)) (Math.Min(2.5, -1.0)) (max 4 2) (Math.Log(8.0, 2.0))
    printfn "%.10f %.10f" Math.PI Math.E
    printfn "%.17g %.17g" (5.3 % 0.7) (1e300 % 3.0)
    printfn "%g %g %d" (float "3.14") (float "  -2.5e3 ") (int (float "3.14" * 100.0))
    printfn "%.17g %.17g %.17g" (Double.Parse "0.1") (float "2.2250738585072011e-308") (float "9007199254740993")

    match Double.TryParse "1.5e400", Double.TryParse "nope", Int32.TryParse " 42 ", Int64.TryParse "-9223372036854775808" with
    | (a, x), (b, y), (c, n), (d, m) -> printfn "%b %g %b %g %b %d %b %d" a x b y c n d m

    printfn "%b %b" (Double.IsNaN nan) (Double.IsInfinity -infinity)

    for x in [ 3.14159265358979; 1e20; 0.00001; 0.0001; 123456789.0; 100000.0; 1000000.0; 100.0; -2.5; 1.5e-7; nan; -infinity; infinity ] do
        printfn "%g|%G|%10g|%-8g|%+g|%0g|%.3g|%e|%E|%.2e|%.0f|%10.3f" x x x x x x x x x x x x

    printfn "%g %g" 1.5f 3.14159265f

    try
        int "2147483648" |> ignore
    with _ ->
        printfn "too large"

    0
