// formats kept as values (handed to one's own functions, stored, partially applied) and printers that take where to write
open System
open System.IO
open System.Text

let log = StringBuilder()

let trace (format: Printf.StringFormat<'T, unit>) = Printf.ksprintf (fun line -> log.Append("trace: ").AppendLine line |> ignore) format

let shout (format: Printf.StringFormat<'T>) = Printf.ksprintf (fun line -> line.ToUpperInvariant()) format

let twice (writer: TextWriter) (format: Format<'T, TextWriter, unit, unit>) =
    Printf.kfprintf (fun () -> writer.Write ";\n") writer format

let fail (format: Printf.StringFormat<'T, 'Result>) : 'T = Printf.ksprintf failwith format

let textOf (format: Printf.StringFormat<'T>) = format.Value

let say (format: Printf.StringFormat<'T, string>) = sprintf format

let table: (string * Printf.StringFormat<int -> string -> string>) list =
    [ "plain", "%d %s"; "padded", "[%04d|%-5s]" ]

[<EntryPoint>]
let main _ =
    trace "nothing to fill"
    trace "%d of %d" 1 2
    let later = trace "%s=%.3f" "pi"
    later Math.PI
    List.iter (trace "item %d") [ 1; 2; 3 ]
    printf "%s" (log.ToString())

    printfn "%s" (shout "%s and %b" "this" true)
    printfn "%s" (say "%c%c" 'o' 'k')
    printfn "%s %s" (textOf "%d%%") (textOf "%-8s|")

    for name, format in table do
        printfn "%s: %s" name (sprintf format 42 "ab")

    let writer = new StringWriter()
    twice writer "%d+%d" 2 3
    twice writer "plain"
    List.iter (twice writer "n%d") [ 7; 8 ]
    List.iter (fprintf writer "%d,") [ 4; 5; 6 ]
    let line = fprintfn writer "%s is %d" "six"
    line 6
    printf "%s" (writer.ToString())

    let built = StringBuilder()
    List.iter (Printf.bprintf built "<%d>") [ 1; 2; 3 ]
    Printf.kbprintf (fun () -> built.Append '!' |> ignore) built "%s" "end"
    printfn "%O" built

    let name, count = "holes", 3
    trace $"{name}: {count}"
    printf "%s" (log.ToString().Split('\n') |> Array.rev |> Array.item 1)
    printfn ""

    try
        fail "broken at %d: %s" 12 "here"
    with e ->
        printfn "%s" e.Message

    printfn "%s" (Printf.kprintf (fun s -> s + "?") "%d%%" 99)
    0
