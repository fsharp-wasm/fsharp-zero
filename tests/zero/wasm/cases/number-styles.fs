/// `TryParse` with `NumberStyles`: the text keeps within what the style allows
module NumberStylesCase

open System
open System.Globalization

let texts =
    [ "12"; "-12"; "+7"; " 12"; "12 "; "\t12\n"; "1.5"; "1,500"; "2e3"; "-.5"; "Infinity"; "-Infinity"; "NaN"; ""; " "; "1 2"; "--1" ]

let styles =
    [ NumberStyles.None
      NumberStyles.AllowLeadingSign
      NumberStyles.Integer
      NumberStyles.Float
      NumberStyles.Float ||| NumberStyles.AllowThousands ]

[<EntryPoint>]
let main _ =
    for style in styles do
        for text in texts do
            let mutable whole = 0L
            let mutable number = 0.0
            let a = Double.TryParse(text, style, CultureInfo.InvariantCulture, &number)

            // the point, the exponent and the separators are not styles of a whole number here
            let b =
                (style &&& enum<NumberStyles> (32 ||| 64 ||| 128) = NumberStyles.None)
                && Int64.TryParse(text, style, CultureInfo.InvariantCulture, &whole)

            let mutable small = 0
            let c = b && Int32.TryParse(text, style, CultureInfo.InvariantCulture, &small)
            printfn "%d '%s' %b %g %b %d %b %d" (int style) (text.Trim()) a number b whole c small

    let mutable none = 1L
    printfn "%b %d" (Int64.TryParse(null, NumberStyles.Integer, CultureInfo.InvariantCulture, &none)) none
    0
