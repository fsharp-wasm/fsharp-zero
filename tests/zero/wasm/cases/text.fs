/// Text in and out: the console, writers, readers, composite formats
module TextCase

open System
open System.IO
open System.Text

type Point =
    { X: int
      Y: int }

    override this.ToString() = sprintf "(%d, %d)" this.X this.Y

let shown (text: string) =
    if isNull text then
        "<null>"
    else
        "'" + text.Replace("\r", "\\r").Replace("\n", "\\n") + "'"

[<EntryPoint>]
let main _ =
    Console.Write "a"
    Console.Write 'b'
    Console.Write 1
    Console.Write 2.5
    Console.Write true
    Console.Write 7L
    Console.WriteLine()
    Console.WriteLine "line"
    Console.WriteLine(null: string)
    Console.WriteLine([| 'x'; 'y' |])
    Console.WriteLine { X = 1; Y = 2 }
    Console.WriteLine(box 42)
    Console.WriteLine(1.0 / 3.0)
    Console.WriteLine("{0}-{1}", 1, "two")
    Console.WriteLine("{1}{0}{1}", 'a', false)
    Console.WriteLine("[{0,6}] [{0,-6}] [{1:D4}] [{2:F3}] [{3:X2}]", 42, 7, 2.0, 255)
    Console.WriteLine("{{{0}}} {1} {2} {3}", 1, 2, 3, 4)
    Console.Write("{0};", 1)
    Console.WriteLine "{0}"
    Console.Out.WriteLine "out"
    Console.Error.WriteLine "not on stdout"

    printfn "%s" (String.Format("{0:D3}|{1,5}|{2}", 7, "ab", { X = 3; Y = 4 }))
    printfn "%s" (String.Format("no holes"))

    let built = StringBuilder()
    built.AppendFormat("{0}+{1}", 1, 2) |> ignore
    Printf.bprintf built " %d %s" 3 "four"
    printfn "%s" (built.ToString())

    // the console as F# names it
    fprintfn stdout "%d" 1
    fprintf stdout "%s|" "a"
    stdout.WriteLine "b"
    stdout.Flush()
    fprintfn stderr "not on stdout either"

    use writer = new StringWriter()
    writer.Write "n="
    writer.Write 5
    writer.WriteLine()
    writer.WriteLine("{0}!", 'c')
    fprintf writer "%05.1f" 3.14159
    fprintfn writer " %b" true
    printfn "%s" (shown (writer.ToString()))

    // a writer passed on as what it derives from
    let emit (target: TextWriter) (items: int list) =
        for item in items do
            fprintf target "%d;" item

        target.Flush()

    let shared = StringBuilder()
    use over = new StringWriter(shared)
    emit over [ 1; 2; 3 ]
    printfn "%s %s" (shared.ToString()) (over.ToString())
    over.Close()

    try
        over.Write "late"
    with :? ObjectDisposedException ->
        printfn "closed"

    printfn "%s" (Printf.kprintf (fun s -> "<" + s + ">") "%d-%d" 1 2)

    do
        use file = new StreamWriter("out.txt")
        file.WriteLine "first"
        fprintfn file "%d" 2

    printfn "%s" (shown (File.ReadAllText "out.txt"))

    do
        use file = new StreamWriter("out.txt", true)
        file.Write "third"

    printfn "%s" (shown (File.ReadAllText "out.txt"))

    use lines = new StringReader("one\ntwo\r\nthree\r\n\nfive")
    let mutable line = lines.ReadLine()

    while not (isNull line) do
        printfn "%s" (shown line)
        line <- lines.ReadLine()

    printfn "%s %d %d" (shown (lines.ReadLine())) (lines.Read()) (lines.Peek())

    use characters = new StringReader("xyz\nrest\nof it")
    printfn "%d %d %d" (characters.Peek()) (characters.Read()) (characters.Peek())
    printfn "%s %s" (shown (characters.ReadLine())) (shown (characters.ReadToEnd()))

    do
        use file = new StreamReader("out.txt")
        printfn "%s %s" (shown (file.ReadLine())) (shown (file.ReadToEnd()))

    // standard input
    printfn "%s" (shown (Console.ReadLine()))
    printfn "%d" (stdin.ReadLine().Length)
    printfn "%s" (shown (Console.In.ReadLine()))
    let rest = Console.In.ReadToEnd()
    printfn "%d %s" rest.Length (shown (rest.Substring(rest.Length - 12)))
    printfn "%s" (shown (Console.ReadLine()))

    printfn "%s|%d %d %d" String.Empty ("abcabc".IndexOfAny [| 'c'; 'b' |]) ("abcabc".IndexOfAny([| 'a' |], 1)) ("abc".IndexOfAny [| 'z' |])
    0
