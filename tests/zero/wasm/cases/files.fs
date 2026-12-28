/// Files and directories in the working directory, and the arguments `main` is given
module FilesCase

open System
open System.IO
open System.Text

/// what an operation raises, by type and message
let attempt (name: string) (work: unit -> unit) =
    try
        work ()
        printfn "%s: ok" name
    with
    | :? FileNotFoundException as e -> printfn "%s: missing file: %s" name e.Message
    | :? DirectoryNotFoundException as e -> printfn "%s: missing directory: %s" name e.Message
    | :? UnauthorizedAccessException as e -> printfn "%s: denied: %s" name e.Message
    | :? IOException as e -> printfn "%s: io: %s" name e.Message

let show (paths: seq<string>) =
    String.Join(", ", paths |> Seq.sort |> Seq.toArray)

let codes (text: string) =
    String.Join(" ", text.ToCharArray() |> Array.map (fun c -> (int c).ToString "X4"))

[<EntryPoint>]
let main argv =
    printfn "%d %s" argv.Length (String.Join("|", argv))

    printfn "%b %b" (File.Exists "a.txt") (Directory.Exists "sub")
    File.WriteAllText("a.txt", "one\ntwo\r\nthree\rfour ü €")
    printfn "%b %s" (File.Exists "a.txt") (codes (File.ReadAllText "a.txt"))
    printfn "%d %s" (File.ReadAllLines "a.txt").Length (String.Join("/", File.ReadAllLines "a.txt"))
    File.AppendAllText("a.txt", "\nfive")
    printfn "%d %d" (File.ReadAllLines "a.txt").Length (File.ReadAllBytes "a.txt").Length

    for mark in [ [| 0xEFuy; 0xBBuy; 0xBFuy; 65uy |]; [| 0xFFuy; 0xFEuy; 65uy; 0uy |]; [| 0xFEuy; 0xFFuy; 0uy; 65uy |]; [||] ] do
        File.WriteAllBytes("marked", mark)
        printfn "[%s] %d" (File.ReadAllText "marked") (File.ReadAllLines "marked").Length

    // larger than one read
    let big = Array.init 200000 (fun i -> byte (i % 251))
    File.WriteAllBytes("big.bin", big)
    let back = File.ReadAllBytes "big.bin"
    printfn "%d %b" back.Length (back = big)

    File.WriteAllLines("lines.txt", [ "x"; "y" ])
    printfn "%s" (codes (File.ReadAllText "lines.txt"))

    Directory.CreateDirectory "sub/deeper/deepest/" |> ignore
    Directory.CreateDirectory "sub/deeper" |> ignore
    File.Copy("a.txt", "sub/b.txt")
    attempt "copy onto" (fun () -> File.Copy("a.txt", "sub/b.txt"))
    File.Copy("lines.txt", "sub/b.txt", true)
    printfn "%s" (codes (File.ReadAllText "sub/b.txt"))
    File.Move("sub/b.txt", "sub/deeper/c.log")
    File.Copy("a.txt", "sub/d.log")
    printfn "%b %b %b" (File.Exists "sub/b.txt") (File.Exists "sub/deeper/c.log") (File.Exists "sub")

    printfn "files %s" (show (Directory.GetFiles "sub"))
    printfn "files %s" (show (Directory.EnumerateFiles "./sub/"))
    printfn "dirs %s" (show (Directory.GetDirectories "sub"))
    printfn "logs %s" (show (Directory.GetFiles("sub", "*.log")))
    printfn "one %s" (show (Directory.EnumerateFiles(".", "?.txt")))
    printfn "all %s" (show (Directory.EnumerateDirectories "."))

    // full paths name the same files
    let here = Directory.GetCurrentDirectory()
    printfn "%b %b" (File.Exists(Path.Combine(here, "a.txt"))) (Path.GetFullPath "sub" = here + "/sub")

    let relative (message: string) = message.Replace(here, "<here>")

    let report name (work: unit -> unit) =
        try
            work ()
            printfn "%s: ok" name
        with
        | :? FileNotFoundException as e -> printfn "%s: missing file: %s" name (relative e.Message)
        | :? DirectoryNotFoundException as e -> printfn "%s: missing directory: %s" name (relative e.Message)
        | :? UnauthorizedAccessException as e -> printfn "%s: denied: %s" name (relative e.Message)
        | :? IOException as e -> printfn "%s: io: %s" name (relative e.Message)

    report "read missing" (fun () -> File.ReadAllText "nothing" |> ignore)
    report "read in missing" (fun () -> File.ReadAllText "no/thing" |> ignore)
    report "read directory" (fun () -> File.ReadAllText "sub" |> ignore)
    report "write in missing" (fun () -> File.WriteAllText("no/thing", ""))
    report "write directory" (fun () -> File.WriteAllText("sub", ""))
    report "delete missing" (fun () -> File.Delete "nothing")
    report "delete in missing" (fun () -> File.Delete "no/thing")
    report "delete directory" (fun () -> File.Delete "sub")
    report "copy missing" (fun () -> File.Copy("nothing", "other"))
    report "move missing" (fun () -> File.Move("nothing", "other"))
    report "move onto" (fun () -> File.Move("a.txt", "lines.txt"))
    report "list missing" (fun () -> Directory.GetFiles "no" |> ignore)
    report "remove full" (fun () -> Directory.Delete "sub")
    report "remove missing" (fun () -> Directory.Delete "no")
    report "make over file" (fun () -> Directory.CreateDirectory "a.txt" |> ignore)
    report "io is the base" (fun () -> raise (IOException "made here"))

    Directory.Delete("sub", true)
    File.Delete "a.txt"
    File.Move("lines.txt", "big.bin", true)
    printfn "%b %b %s" (Directory.Exists "sub") (File.Exists "a.txt") (codes (File.ReadAllText "big.bin"))
    File.Delete "big.bin"
    File.Delete "marked"
    printfn "left: %d" (Directory.GetFiles ".").Length
    0
