/// Paths, encodings, the environment, and the dictionary of the concurrent namespace
module Platform

open System
open System.Buffers
open System.Collections.Concurrent
open System.IO
open System.Text
open System.Threading

let show (text: string) =
    if isNull text then "<null>" else "'" + text + "'"

let paths =
    [ null
      ""
      "/"
      "a"
      "/a"
      "a/b"
      "/a//b///c.txt"
      "a/b/"
      ".hidden"
      "dir.d/name"
      "x.tar.gz"
      "name."
      "//"
      "../up/./x" ]

let dump (bytes: byte[]) =
    String.Join(" ", bytes |> Array.map (fun b -> b.ToString "X2"))

let units (text: string) =
    String.Join(" ", text.ToCharArray() |> Array.map (fun c -> (int c).ToString "X4"))

[<EntryPoint>]
let main _ =
    for path in paths do
        printfn
            "%s dir=%s file=%s stem=%s ext=%s %b %b change=%s|%s|%s"
            (show path)
            (show (Path.GetDirectoryName path))
            (show (Path.GetFileName path))
            (show (Path.GetFileNameWithoutExtension path))
            (show (Path.GetExtension path))
            (Path.HasExtension path)
            (Path.IsPathRooted path)
            (show (Path.ChangeExtension(path, "md")))
            (show (Path.ChangeExtension(path, ".md")))
            (show (Path.ChangeExtension(path, null)))

    printfn "%s %s %s" (Path.Combine("a", "b")) (Path.Combine("a/", "/b")) (Path.Combine("", "b"))
    printfn "%s %s" (Path.Combine("a", "", "c")) (Path.Combine("/r", "s", "t", "u"))
    printfn "%s" (Path.Combine("1", "2", "3", "4", "5"))

    for path in [ "/a/b/.."; "/a/b/../"; "/a/./b//c"; "/.."; "/a/.."; "/a/b/." ] do
        printfn "%s -> %s" path (Path.GetFullPath path)

    printfn "%c %c %c" Path.DirectorySeparatorChar Path.PathSeparator Path.AltDirectorySeparatorChar
    printfn "%d %d" (Path.GetInvalidPathChars().Length) (Path.GetInvalidFileNameChars().Length)

    let text = "aé€😀" + string (char 0xD800) + "z"
    let utf8 = Encoding.UTF8.GetBytes text
    printfn "%s %d" (dump utf8) (Encoding.UTF8.GetByteCount text)
    printfn "%s" (units (Encoding.UTF8.GetString utf8))
    let utf16 = Encoding.Unicode.GetBytes text
    printfn "%s %d" (dump utf16) (Encoding.Unicode.GetByteCount text)
    printfn "%s" (units (Encoding.Unicode.GetString utf16))

    let broken =
        [| 0x41; 0x80; 0xC0; 0xAF; 0xE0; 0x80; 0x41; 0xE2; 0x82; 0x41; 0xED; 0xA0; 0x80; 0xF0; 0x9F; 0x98; 0xF4; 0x90; 0x80; 0xFF; 0xC3 |]
        |> Array.map byte

    printfn "%s" (units (Encoding.UTF8.GetString broken))
    printfn "%s" (units (Encoding.UTF8.GetString(broken, 7, 3)))
    printfn "%s" (units (Encoding.Unicode.GetString [| 0x41uy; 0uy; 0x00uy; 0xDCuy; 0x42uy |]))

    printfn "%s %s" (show (Environment.GetEnvironmentVariable "FSZ_CASE_VARIABLE")) (show (Environment.GetEnvironmentVariable "FSZ_NOT_SET"))
    Environment.SetEnvironmentVariable("FSZ_NOT_SET", "now")
    printfn "%s" (show (Environment.GetEnvironmentVariable "FSZ_NOT_SET"))
    Environment.SetEnvironmentVariable("FSZ_NOT_SET", "")
    printfn "%s" (show (Environment.GetEnvironmentVariable "FSZ_NOT_SET"))
    Environment.SetEnvironmentVariable("FSZ_NOT_SET", null)
    printfn "%s %b" (show (Environment.GetEnvironmentVariable "FSZ_NOT_SET")) (Environment.NewLine = "\n")

    let cache = ConcurrentDictionary<string, int>()
    let length (key: string) =
        printfn "  computing %s" key
        key.Length

    for key in [ "one"; "three"; "one" ] do
        printfn "%d" (cache.GetOrAdd(key, Func<string, int> length))

    printfn "%d %d" (cache.GetOrAdd("one", 99)) (cache.GetOrAdd("two", 2))
    printfn "%d %d" (cache.AddOrUpdate("one", 1, fun _ old -> old * 10)) (cache.AddOrUpdate("nine", 9, fun _ old -> old * 10))
    printfn "%d" (cache.AddOrUpdate("four", (fun key -> key.Length), (fun _ old -> old + 1)))
    let found, value = cache.TryRemove "one"
    let again, rest = cache.TryRemove "one"
    printfn "%b %d %b %d %d %b" found value again rest cache.Count cache.IsEmpty

    let rented = ArrayPool<byte>.Shared.Rent 100
    printfn "%d %d %d" rented.Length (ArrayPool<int>.Shared.Rent 1).Length (ArrayPool<char>.Shared.Rent 0).Length
    ArrayPool<byte>.Shared.Return rented

    let token = CancellationToken.None
    token.ThrowIfCancellationRequested()
    printfn "%b" token.IsCancellationRequested

    async {
        let! current = Async.CancellationToken
        printfn "%b %b" current.IsCancellationRequested Async.DefaultCancellationToken.IsCancellationRequested
    }
    |> Async.RunSynchronously

    0
