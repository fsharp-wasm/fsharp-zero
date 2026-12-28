// `%a`: a function of the program writes a value, into the text, a writer or a builder

open System.IO
open System.Text
open Microsoft.FSharp.Core.Printf

type Point = { X: int; Y: int }

let show () (p: Point) = sprintf "(%d,%d)" p.X p.Y
let write (writer: TextWriter) (p: Point) = fprintf writer "<%d %d>" p.X p.Y
let append (builder: StringBuilder) (p: Point) = bprintf builder "[%d %d]" p.X p.Y

[<EntryPoint>]
let main _ =
    let p, q = { X = 1; Y = 2 }, { X = 3; Y = 4 }
    printfn "%s" (sprintf "from %a to %a!" show p show q)
    printfn "a %a b %a c" write p write q
    let writer = new StringWriter()
    fprintf writer "%s%a-%a" "f" write p write q
    printfn "%s" (writer.ToString())
    let builder = StringBuilder()
    bprintf builder "%d %a;" 7 append p
    printfn "%s" (builder.ToString())
    let line: int -> string = sprintf "%a %d" show q
    printfn "%s|%s" (line 1) (line 2)
    printfn "%s %s" System.Boolean.TrueString System.Boolean.FalseString
    0
