/// What a program asks of the platform: text encodings, the environment, paths.  As .NET behaves on Linux; the
/// method names follow `Name_signature`, as the mutable collections have them.
namespace FSharp.Zero.Prelude

type TextEncoding =
    | Utf8
    | Utf16

module Encodings =
    let get_UTF8_ () = Utf8
    let get_Unicode_ () = Utf16

    let private utf8Count (text: string) =
        let mutable count = 0
        Runtime.utf8 text (fun _ -> count <- count + 1)
        count

    /// a UTF-16 unit, or U+FFFD if it is half a surrogate pair without the other half
    let private paired (text: string) (i: int) =
        let c = int text.[i]
        let high (c: int) = c >= 0xD800 && c <= 0xDBFF
        let low (c: int) = c >= 0xDC00 && c <= 0xDFFF

        if high c && not (i + 1 < text.Length && low (int text.[i + 1])) then 0xFFFD
        elif low c && not (i > 0 && high (int text.[i - 1])) then 0xFFFD
        else c

    let GetByteCount_s (encoding: TextEncoding) (text: string) =
        match encoding with
        | Utf8 -> utf8Count text
        | Utf16 -> 2 * text.Length

    let GetBytes_s (encoding: TextEncoding) (text: string) : byte[] =
        let bytes = Array.zeroCreate<byte> (GetByteCount_s encoding text)

        match encoding with
        | Utf8 ->
            let mutable at = 0

            Runtime.utf8 text (fun b ->
                bytes.[at] <- byte b
                at <- at + 1)
        | Utf16 ->
            for i in 0 .. text.Length - 1 do
                let unit = paired text i
                bytes.[2 * i] <- byte unit
                bytes.[2 * i + 1] <- byte (unit >>> 8)

        bytes

    /// every maximal part of a sequence that cannot be completed is one U+FFFD, as .NET decodes
    let private ofUtf8 (bytes: byte[]) (start: int) (count: int) : string =
        // a byte never gives more than one UTF-16 unit
        let chars = Array.zeroCreate<char> count
        let mutable length = 0
        let mutable i = start
        let limit = start + count

        let add (c: int) =
            chars.[length] <- char c
            length <- length + 1

        while i < limit do
            let first = int bytes.[i]
            i <- i + 1

            if first < 0x80 then
                add first
            elif first < 0xC2 || first > 0xF4 then
                add 0xFFFD
            else
                let mutable missing = if first < 0xE0 then 1 elif first < 0xF0 then 2 else 3
                let mutable code = first &&& (0x3F >>> missing)
                // the second byte's range excludes overlong forms, surrogates and what is beyond Unicode
                let mutable least = if first = 0xE0 then 0xA0 elif first = 0xF0 then 0x90 else 0x80
                let mutable most = if first = 0xED then 0x9F elif first = 0xF4 then 0x8F else 0xBF

                while missing > 0 && i < limit && int bytes.[i] >= least && int bytes.[i] <= most do
                    code <- (code <<< 6) ||| (int bytes.[i] &&& 0x3F)
                    i <- i + 1
                    missing <- missing - 1
                    least <- 0x80
                    most <- 0xBF

                if missing > 0 then
                    add 0xFFFD
                elif code < 0x10000 then
                    add code
                else
                    add (0xD800 + ((code - 0x10000) >>> 10))
                    add (0xDC00 + ((code - 0x10000) &&& 0x3FF))

        Runtime.ofChars chars 0 length

    let private ofUtf16 (bytes: byte[]) (start: int) (count: int) : string =
        let units =
            Array.init (count / 2) (fun i -> char (int bytes.[start + 2 * i] ||| (int bytes.[start + 2 * i + 1] <<< 8)))

        let text = Runtime.ofChars units 0 units.Length
        let valid = Array.init units.Length (fun i -> char (paired text i))
        // a byte left over is no unit
        let ending = if count % 2 = 0 then "" else "\uFFFD"
        Runtime.ofChars valid 0 valid.Length + ending

    let GetString_xii (encoding: TextEncoding) (bytes: byte[]) (start: int) (count: int) : string =
        if isNull bytes then
            nullArg "bytes"
        elif start < 0 || count < 0 || count > bytes.Length - start then
            raise (System.ArgumentOutOfRangeException "bytes")
        else
            match encoding with
            | Utf8 -> ofUtf8 bytes start count
            | Utf16 -> ofUtf16 bytes start count

    let GetString_x (encoding: TextEncoding) (bytes: byte[]) : string =
        if isNull bytes then nullArg "bytes" else GetString_xii encoding bytes 0 bytes.Length

module Stopwatches =
    let GetTimestamp_ () = Runtime.timestamp ()

module Environments =
    /// read from the host when first asked for, and changed by the program after that
    let mutable private variables: Map<string, string> option = None

    /// the NUL-terminated strings the host hands over: the environment, or the arguments
    let private fromHost (sizes: int -> int -> int) (get: int -> int -> int) : string[] =
        Runtime.reserve 8
        sizes 0 4 |> ignore
        let count = Wasm.load32 0
        let size = Wasm.load32 4
        // the host wants a pointer to each entry; the entries themselves are read from one block
        let block = 8 + 4 * count
        Runtime.reserve (block + size)
        get 8 block |> ignore
        let text = Encodings.GetString_x Utf8 (Runtime.fromMemory block size)
        // every entry ends with a NUL, so the last part is empty
        Array.sub (text.Split('\000')) 0 count

    let private hostEnvironment () : Map<string, string> =
        fromHost (fun count size -> Wasm.environSizesGet count size) (fun at block -> Wasm.environGet at block)
        |> Array.fold
            (fun map entry ->
                match entry.IndexOf '=' with
                | at when at > 0 -> Map.add (entry.Substring(0, at)) (entry.Substring(at + 1)) map
                | _ -> map)
            Map.empty

    /// the name of the program and its arguments
    let GetCommandLineArgs_ () : string[] =
        fromHost (fun count size -> Wasm.argsSizesGet count size) (fun at block -> Wasm.argsGet at block)

    /// what `main` is given: the arguments without the program's name
    let arguments () : string[] =
        let all = GetCommandLineArgs_ ()
        if all.Length = 0 then all else Array.sub all 1 (all.Length - 1)

    let private all () =
        match variables with
        | Some known -> known
        | None ->
            let read = hostEnvironment ()
            variables <- Some read
            read

    let tryVariable (name: string) = Map.tryFind name (all ())

    let GetEnvironmentVariable_s (name: string) : string =
        if isNull name then
            nullArg "variable"
        else
            match tryVariable name with
            | Some value -> value
            | None -> null

    let SetEnvironmentVariable_ss (name: string) (value: string) : unit =
        if isNull name then
            nullArg "variable"
        else
            variables <- Some(if isNull value then Map.remove name (all ()) else Map.add name value (all ()))

    /// WASI has no current directory; `PWD` says where the program was started
    let get_CurrentDirectory_ () : string =
        match tryVariable "PWD" with
        | Some directory when directory.Length > 0 && directory.[0] = '/' -> directory
        | _ -> "/"

    let get_NewLine_ () = "\n"
    /// there are no threads
    let get_ProcessorCount_ () = 1

/// `System.IO.Path` on Linux: text only, nothing here asks a file system
module Paths =
    let private required (name: string) (path: string) = if isNull path then nullArg name else path

    let IsPathRooted_s (path: string) = not (isNull path) && path.Length > 0 && path.[0] = '/'

    let private join (first: string) (next: string) =
        if next = "" then first
        elif first = "" || IsPathRooted_s next then next
        elif first.[first.Length - 1] = '/' then first + next
        else first + "/" + next

    let Combine_ss (a: string) (b: string) = join (required "path1" a) (required "path2" b)

    let Combine_sss (a: string) (b: string) (c: string) = join (Combine_ss a b) (required "path3" c)

    let Combine_ssss (a: string) (b: string) (c: string) (d: string) =
        join (Combine_sss a b c) (required "path4" d)

    let Combine_S (paths: string[]) =
        if isNull paths then
            nullArg "paths"
        else
            paths |> Array.fold (fun path next -> join path (required "paths" next)) ""

    let GetFileName_s (path: string) : string =
        if isNull path then null else path.Substring(path.LastIndexOf '/' + 1)

    /// runs of separators become one
    let private collapsed (path: string) =
        let kept =
            path.ToCharArray()
            |> Array.indexed
            |> Array.choose (fun (i, c) -> if c = '/' && i > 0 && path.[i - 1] = '/' then None else Some c)

        Runtime.ofChars kept 0 kept.Length

    let GetDirectoryName_s (path: string) : string =
        if isNull path || path = "" then
            null
        else
            let root = if path.[0] = '/' then 1 else 0

            if path.Length <= root then
                null
            else
                let mutable at = path.Length
                let mutable found = false

                while not found && at > root do
                    at <- at - 1
                    found <- path.[at] = '/'

                while at > root && path.[at - 1] = '/' do
                    at <- at - 1

                collapsed (path.Substring(0, at))

    /// where the extension of the last name begins, or -1
    let private dot (path: string) =
        let at = path.LastIndexOf '.'
        if at > path.LastIndexOf '/' then at else -1

    let GetExtension_s (path: string) : string =
        if isNull path then
            null
        else
            match dot path with
            | at when at >= 0 && at < path.Length - 1 -> path.Substring at
            | _ -> ""

    let HasExtension_s (path: string) = not (isNull path) && GetExtension_s path <> ""

    let GetFileNameWithoutExtension_s (path: string) : string =
        if isNull path then
            null
        else
            let name = GetFileName_s path

            match dot name with
            | -1 -> name
            | at -> name.Substring(0, at)

    let ChangeExtension_ss (path: string) (extension: string) : string =
        if isNull path then
            null
        elif path = "" then
            ""
        else
            let stem =
                match dot path with
                | -1 -> path
                | at -> path.Substring(0, at)

            if isNull extension then stem
            elif extension.Length > 0 && extension.[0] = '.' then stem + extension
            else stem + "." + extension

    /// `.` and `..` are resolved as text; a separator at the end stays
    let GetFullPath_s (path: string) : string =
        if required "path" path = "" then
            invalidArg "path" "The value cannot be an empty string."
        else
            let whole = if IsPathRooted_s path then path else join (Environments.get_CurrentDirectory_ ()) path

            let segments =
                whole.Split('/')
                |> Array.fold
                    (fun kept segment ->
                        match segment, kept with
                        | ("" | "."), _ -> kept
                        | "..", _ :: rest -> rest
                        | "..", [] -> []
                        | name, _ -> name :: kept)
                    []

            let resolved = "/" + String.concat "/" (List.rev segments)

            if not segments.IsEmpty && whole.[whole.Length - 1] = '/' then
                resolved + "/"
            else
                resolved

    let GetTempPath_ () =
        match Environments.tryVariable "TMPDIR" with
        | Some directory when directory <> "" ->
            if directory.[directory.Length - 1] = '/' then directory else directory + "/"
        | _ -> "/tmp/"

    let GetInvalidPathChars_ () : char[] = [| '\000' |]
    let GetInvalidFileNameChars_ () : char[] = [| '\000'; '/' |]

/// `ArrayPool<'T>.Shared`: the collector is the pool.  Only the length a rented array has is kept: .NET's powers of two.
type ArrayPool<'T> = | Shared

module ArrayPools =
    let get_Shared_ () : ArrayPool<'T> = Shared

    let Rent_i (_: ArrayPool<'T>) (length: int) : 'T[] =
        if length < 0 then
            raise (System.ArgumentOutOfRangeException "minimumLength")
        else
            let mutable size = 16

            while size < length do
                size <- size * 2

            Array.zeroCreate (if length = 0 then 0 else size)

    let Return_xx (_: ArrayPool<'T>) (_: 'T[]) (_: bool) = ()

/// `Array.Parallel`: there is one thread, so one element after the other
module Parallel =
    let map (f: 'a -> 'b) (array: 'a[]) = ArrayModule.map f array
    let mapi (f: int -> 'a -> 'b) (array: 'a[]) = ArrayModule.mapi f array
    let iter (f: 'a -> unit) (array: 'a[]) = ArrayModule.iter f array
    let iteri (f: int -> 'a -> unit) (array: 'a[]) = ArrayModule.iteri f array
    let init (count: int) (f: int -> 'a) = ArrayModule.init count f
    let choose (f: 'a -> 'b option) (array: 'a[]) = ArrayModule.choose f array
    let collect (f: 'a -> 'b[]) (array: 'a[]) = ArrayModule.collect f array
