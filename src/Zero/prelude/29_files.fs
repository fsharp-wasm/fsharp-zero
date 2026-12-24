/// `System.IO.File` and `Directory` over WASI, as .NET behaves on Linux.  A program sees only the directories its host
/// opened for it (`fsz run`: the working directory and what `--dir` names); anything else is denied.
namespace FSharp.Zero.Prelude

/// The calls of WASI.  Memory: [0] the iovec and [8] what a call returns, [16] the status of a file, [128..] a path
/// or the data.  Nothing is kept there between two calls.
module private Wasi =
    [<Literal>]
    let Result = 8

    [<Literal>]
    let Status = 16

    [<Literal>]
    let Data = 128

    [<Literal>]
    let Chunk = 65536

    // error numbers of preview1
    [<Literal>]
    let Denied = 2

    [<Literal>]
    let Exists = 20

    [<Literal>]
    let IsDirectory = 31

    [<Literal>]
    let NoEntry = 44

    [<Literal>]
    let NotDirectory = 54

    [<Literal>]
    let NotEmpty = 55

    [<Literal>]
    let NotPermitted = 63

    [<Literal>]
    let NotCapable = 76

    // what a path is
    [<Literal>]
    let Directory = 3

    [<Literal>]
    let Link = 7

    // open flags
    [<Literal>]
    let Create = 1

    [<Literal>]
    let MustBeDirectory = 2

    [<Literal>]
    let MustBeNew = 4

    [<Literal>]
    let Truncate = 8

    [<Literal>]
    let Append = 1

    // rights: what an opened file may be used for
    let reading = 2L ||| 4L ||| (1L <<< 21)
    let writing = 64L ||| 4L ||| (1L <<< 21)
    let listing = (1L <<< 14) ||| (1L <<< 21)

    let private put (at: int) (text: string) : int =
        let bytes = Encodings.GetBytes_s Utf8 text
        Runtime.toMemory at bytes
        bytes.Length

    let private text (at: int) (length: int) =
        Encodings.GetString_x Utf8 (Runtime.fromMemory at length)

    /// the directories the host opened, the deepest first: a path belongs to the first that holds it
    let private opened: (string * int) list =
        let rec from (fd: int) =
            Runtime.reserve Data

            if Wasm.fdPrestatGet fd Result <> 0 then
                []
            else
                let length = Wasm.load32 (Result + 4)
                Runtime.reserve (Data + length)
                Wasm.fdPrestatDirName fd Data length |> ignore
                (text Data length, fd) :: from (fd + 1)

        from 3 |> List.sortBy (fun (name, _) -> -name.Length)

    /// the opened directory that holds a full path, and the path below it
    let private locate (full: string) : (int * string) option =
        opened
        |> List.tryPick (fun (name, fd) ->
            let root = if name = "/" then "" else name

            if full = root then
                Some(fd, ".")
            elif full.StartsWith(root + "/") then
                let rest = full.Substring(root.Length + 1)
                Some(fd, (if rest = "" then "." else rest))
            else
                None)

    /// runs `call` with the directory and the path in memory; a path no opened directory holds is not to be had
    let at (full: string) (call: int -> int -> int) : int =
        match locate full with
        | None -> NotCapable
        | Some(fd, rest) ->
            let length = put Data rest
            call fd length

    /// what is at a path (links followed), or the error number
    let kind (full: string) : Result<int, int> =
        let errno = at full (fun fd length -> Wasm.pathFilestatGet fd 1 Data length Status)

        if errno = 0 then
            Ok(Wasm.load8 (Status + 16))
        else
            Error errno

    let isDirectory (full: string) =
        match kind full with
        | Ok found -> found = Directory
        | Error _ -> false

    /// .NET tells a missing file from a missing directory on the way to it
    let fail (errno: int) (full: string) : 'T =
        match errno with
        | NoEntry
        | NotDirectory ->
            if errno = NoEntry && isDirectory (Paths.GetDirectoryName_s full) then
                raise (System.IO.FileNotFoundException("Could not find file '" + full + "'."))
            else
                raise (System.IO.DirectoryNotFoundException("Could not find a part of the path '" + full + "'."))
        | Denied
        | NotPermitted
        | NotCapable
        | IsDirectory -> raise (System.UnauthorizedAccessException("Access to the path '" + full + "' is denied."))
        | Exists -> raise (System.IO.IOException("The file '" + full + "' already exists."))
        | NotEmpty -> raise (System.IO.IOException("Directory not empty : '" + full + "'"))
        | _ -> raise (System.IO.IOException("Input/output error " + string errno + " : '" + full + "'"))

    let check (errno: int) (full: string) =
        if errno <> 0 then
            fail errno full

    let private openFile (full: string) (flags: int) (rights: int64) (fdFlags: int) : int =
        let errno =
            at full (fun fd length -> Wasm.pathOpen fd 1 Data length flags rights 0L fdFlags Result)

        check errno full
        Wasm.load32 Result

    /// opens, lets `using` work on the file, and closes it whatever happens
    let private withFile (full: string) (flags: int) (rights: int64) (fdFlags: int) (using: int -> 'T) : 'T =
        let fd = openFile full flags rights fdFlags

        try
            using fd
        finally
            Wasm.fdClose fd |> ignore

    let read (full: string) : byte[] =
        // a directory opens for reading, and only the first read would say what it is
        if isDirectory full then
            fail IsDirectory full
        else
            withFile full 0 reading 0 (fun fd ->
                Runtime.reserve (Data + Chunk)
                let parts: ResizeArray<byte[]> = ResizeArrays.New_ ()

                let rec next () =
                    Wasm.store32 0 Data
                    Wasm.store32 4 Chunk
                    check (Wasm.fdRead fd 0 1 Result) full
                    let count = Wasm.load32 Result

                    if count > 0 then
                        ResizeArrays.Add_x parts (Runtime.fromMemory Data count)
                        next ()

                next ()
                Array.concat (ResizeArrays.ToArray_ parts))

    let write (full: string) (flags: int) (fdFlags: int) (bytes: byte[]) : unit =
        withFile full (Create ||| flags) writing fdFlags (fun fd ->
            Runtime.toMemory Data bytes
            check (Runtime.send fd Data (Data + bytes.Length)) full)

    /// 64 bits of memory, low half first
    let private load64 (at: int) =
        int64 (uint32 (Wasm.load32 at)) ||| (int64 (uint32 (Wasm.load32 (at + 4))) <<< 32)

    /// the names in a directory and what each is, in the order the host gives them
    let entries (full: string) : (string * int) list =
        withFile full MustBeDirectory listing 0 (fun fd ->
            Runtime.reserve (Data + Chunk)

            // an entry is {next cookie, inode, length of the name, type} in 24 bytes, then the name
            let rec page (cookie: int64) (found: (string * int) list) =
                check (Wasm.fdReaddir fd Data Chunk cookie Result) full
                let used = Wasm.load32 Result

                let rec entry (offset: int) (cookie: int64) (found: (string * int) list) =
                    let whole =
                        offset + 24 <= used && offset + 24 + Wasm.load32 (Data + offset + 16) <= used

                    if whole then
                        let length = Wasm.load32 (Data + offset + 16)
                        let name = text (Data + offset + 24) length

                        let found =
                            if name = "." || name = ".." then
                                found
                            else
                                (name, Wasm.load8 (Data + offset + 20)) :: found

                        entry (offset + 24 + length) (load64 (Data + offset)) found
                    else
                        cookie, found

                let next, found = entry 0 cookie found
                // a page that is not full is the last one
                if used < Chunk then List.rev found else page next found

            page 0L [])

module Files =
    /// the full path, or what .NET throws for one that is null or empty
    let private full (path: string) = Paths.GetFullPath_s path

    let Exists_s (path: string) =
        if isNull path || path = "" then
            false
        else
            match Wasi.kind (full path) with
            | Ok found -> found <> Wasi.Directory
            | Error _ -> false

    let ReadAllBytes_s (path: string) : byte[] = Wasi.read (full path)

    /// a byte order mark says which encoding it is; without one it is UTF-8
    let ReadAllText_s (path: string) : string =
        let bytes = ReadAllBytes_s path

        let starts (mark: int list) =
            bytes.Length >= mark.Length
            && List.forall (fun (i, b) -> int bytes.[i] = b) (List.indexed mark)

        let decode (encoding: TextEncoding) (skip: int) =
            Encodings.GetString_xii encoding bytes skip (bytes.Length - skip)

        if starts [ 0xEF; 0xBB; 0xBF ] then
            decode Utf8 3
        elif starts [ 0xFF; 0xFE ] then
            decode Utf16 2
        elif starts [ 0xFE; 0xFF ] then
            let swapped =
                Array.init (bytes.Length - 2) (fun i ->
                    let other = if i % 2 = 0 then i + 3 else i + 1
                    if other < bytes.Length then bytes.[other] else bytes.[i + 2])

            Encodings.GetString_x Utf16 swapped
        else
            decode Utf8 0

    /// lines end with `\n`, `\r\n` or `\r`; the end of the last one begins no further line
    let ReadAllLines_s (path: string) : string[] =
        let lines = (ReadAllText_s path).Replace("\r\n", "\n").Replace('\r', '\n').Split('\n')

        if lines.[lines.Length - 1] = "" then
            Array.sub lines 0 (lines.Length - 1)
        else
            lines

    let ReadLines_s (path: string) = Sequences.ofArray (ReadAllLines_s path)

    let private encoded (text: string) =
        Encodings.GetBytes_s Utf8 (if isNull text then "" else text)

    let WriteAllBytes_sx (path: string) (bytes: byte[]) : unit =
        if isNull bytes then
            nullArg "bytes"
        else
            Wasi.write (full path) Wasi.Truncate 0 bytes

    let WriteAllText_ss (path: string) (text: string) : unit =
        Wasi.write (full path) Wasi.Truncate 0 (encoded text)

    let AppendAllText_ss (path: string) (text: string) : unit =
        Wasi.write (full path) 0 Wasi.Append (encoded text)

    let private joined (lines: string[]) =
        String.concat "" (Array.map (fun line -> line + "\n") lines)

    let WriteAllLines_sS (path: string) (lines: string[]) : unit = WriteAllText_ss path (joined lines)

    let WriteAllLines_sq (path: string) (lines: Sequence<string>) : unit =
        WriteAllLines_sS path (SeqModule.toArray lines)

    let AppendAllLines_sq (path: string) (lines: Sequence<string>) : unit =
        AppendAllText_ss path (joined (SeqModule.toArray lines))

    /// no error for a file that is not there, unless its directory is not there either
    let Delete_s (path: string) : unit =
        let path = full path

        if Wasi.isDirectory path then
            Wasi.fail Wasi.IsDirectory path
        else
            let errno = Wasi.at path (fun fd length -> Wasm.pathUnlinkFile fd Wasi.Data length)

            if not (errno = Wasi.NoEntry && Wasi.isDirectory (Paths.GetDirectoryName_s path)) then
                Wasi.check errno path

    let Copy_ssx (source: string) (target: string) (overwrite: bool) : unit =
        let bytes = Wasi.read (full source)
        let flags = if overwrite then Wasi.Truncate else Wasi.MustBeNew
        Wasi.write (full target) flags 0 bytes

    let Copy_ss (source: string) (target: string) : unit = Copy_ssx source target false

    let Move_ssx (source: string) (target: string) (overwrite: bool) : unit =
        let source = full source
        let target = full target

        match Wasi.kind source with
        | Error errno -> Wasi.fail errno source
        | Ok _ when not overwrite && Exists_s target -> Wasi.fail Wasi.Exists target
        | Ok _ ->
            // both paths one after the other, each relative to the opened directory that holds it
            let errno =
                Wasi.at source (fun fromFd fromLength ->
                    let from = Runtime.fromMemory Wasi.Data fromLength

                    Wasi.at target (fun toFd toLength ->
                        let toPath = Wasi.Data + fromLength
                        Runtime.toMemory toPath (Runtime.fromMemory Wasi.Data toLength)
                        Runtime.toMemory Wasi.Data from
                        Wasm.pathRename fromFd Wasi.Data fromLength toFd toPath toLength))

            Wasi.check errno target

    let Move_ss (source: string) (target: string) : unit = Move_ssx source target false

type DirectoryInfo = { FullName: string }

module Directories =
    let private full (path: string) = Paths.GetFullPath_s path

    /// without the separator a path may end in
    let private trimmed (path: string) =
        if path.Length > 1 && path.[path.Length - 1] = '/' then
            path.Substring(0, path.Length - 1)
        else
            path

    let Exists_s (path: string) =
        not (isNull path) && path <> "" && Wasi.isDirectory (full path)

    let GetCurrentDirectory_ () : string = Environments.get_CurrentDirectory_ ()

    /// every directory on the way that is missing is made
    let CreateDirectory_s (path: string) : DirectoryInfo =
        let target = trimmed (full path)

        let rec create (directory: string) =
            if not (Wasi.isDirectory directory) then
                let parent = Paths.GetDirectoryName_s directory

                if not (isNull parent) then
                    create parent

                let errno = Wasi.at directory (fun fd length -> Wasm.pathCreateDirectory fd Wasi.Data length)

                // a parent outside what was opened is not made, and need not be
                if errno <> 0 && not (Wasi.isDirectory directory) && not (errno = Wasi.NotCapable && directory <> target) then
                    Wasi.fail errno directory

        create target
        { FullName = target }

    /// `*` stands for any characters, `?` for one; `*.*` is every name, as .NET reads it
    let private matches (pattern: string) (name: string) =
        let rec at (p: int) (n: int) =
            if p = pattern.Length then
                n = name.Length
            elif pattern.[p] = '*' then
                at (p + 1) n || (n < name.Length && at p (n + 1))
            else
                n < name.Length
                && (pattern.[p] = '?' || pattern.[p] = name.[n])
                && at (p + 1) (n + 1)

        pattern = "*" || pattern = "*.*" || at 0 0

    /// the entries that are wanted, each as the given path with the name behind it
    let private listed (path: string) (pattern: string) (wanted: bool -> bool) : string[] =
        let directory = full path

        match Wasi.kind directory with
        | Ok kind when kind = Wasi.Directory ->
            Wasi.entries directory
            |> List.filter (fun (name, kind) ->
                let isDirectory =
                    if kind = Wasi.Link || kind = 0 then
                        Wasi.isDirectory (directory + "/" + name)
                    else
                        kind = Wasi.Directory

                wanted isDirectory && matches pattern name)
            |> List.map (fun (name, _) -> Paths.Combine_ss path name)
            |> List.toArray
        | Ok _ -> raise (System.IO.IOException("The directory name '" + directory + "' is invalid."))
        | Error errno ->
            let errno = if errno = Wasi.NoEntry then Wasi.NotDirectory else errno
            Wasi.fail errno directory

    let GetFiles_ss (path: string) (pattern: string) = listed path pattern not
    let GetFiles_s (path: string) = GetFiles_ss path "*"
    let GetDirectories_ss (path: string) (pattern: string) = listed path pattern id
    let GetDirectories_s (path: string) = GetDirectories_ss path "*"
    let EnumerateFiles_ss (path: string) (pattern: string) = Sequences.ofArray (GetFiles_ss path pattern)
    let EnumerateFiles_s (path: string) = EnumerateFiles_ss path "*"
    let EnumerateDirectories_ss (path: string) (pattern: string) = Sequences.ofArray (GetDirectories_ss path pattern)
    let EnumerateDirectories_s (path: string) = EnumerateDirectories_ss path "*"

    let EnumerateFileSystemEntries_s (path: string) =
        Sequences.ofArray (listed path "*" (fun _ -> true))

    let Delete_sx (path: string) (recursive: bool) : unit =
        let target = trimmed (full path)

        let rec remove (directory: string) =
            if recursive then
                for name, kind in Wasi.entries directory do
                    let child = directory + "/" + name

                    // a link is removed, not what it points to
                    if kind = Wasi.Directory then
                        remove child
                    else
                        Wasi.check (Wasi.at child (fun fd length -> Wasm.pathUnlinkFile fd Wasi.Data length)) child

            Wasi.check (Wasi.at directory (fun fd length -> Wasm.pathRemoveDirectory fd Wasi.Data length)) directory

        match Wasi.kind target with
        | Ok kind when kind = Wasi.Directory -> remove target
        | Ok _ -> raise (System.IO.IOException("The directory name is invalid. : '" + target + "'"))
        | Error errno ->
            Wasi.fail (if errno = Wasi.NoEntry then Wasi.NotDirectory else errno) target

    let Delete_s (path: string) : unit = Delete_sx path false

module DirectoryInfos =
    let get_FullName_ (info: DirectoryInfo) = info.FullName
    let get_Name_ (info: DirectoryInfo) = Paths.GetFileName_s info.FullName
    let get_Exists_ (info: DirectoryInfo) = Wasi.isDirectory info.FullName
