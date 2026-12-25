/// Text in and out: `TextWriter`, `TextReader` and the console.  What is written is made into a string where it is
/// compiled, as for an interpolated string; a writer only takes it.
namespace FSharp.Zero.Prelude

/// a place text goes to: the console, a string, a file
type TextWriter =
    { Append: string -> unit
      Flush: unit -> unit
      /// what `ToString` gives: the text so far for a `StringWriter`
      Contents: unit -> string
      mutable Open: bool }

    member this.Close() =
        if this.Open then
            this.Flush()
            this.Open <- false

    interface System.IDisposable with
        member this.Dispose() = this.Close()

module TextWriters =
    let make (append: string -> unit) (flush: unit -> unit) (contents: unit -> string) : TextWriter =
        { Append = append
          Flush = flush
          Contents = contents
          Open = true }

    /// `TextWriter.Null`: takes everything and keeps nothing
    let Null_ () : TextWriter = make ignore ignore (fun () -> "")

    /// what `Write` and `WriteLine` come to
    let append (writer: TextWriter) (text: string) : unit =
        if writer.Open then
            writer.Append text
        else
            raise (System.ObjectDisposedException "Cannot write to a closed TextWriter.")

    let Flush_ (writer: TextWriter) : unit = writer.Flush()

    let Close_ (writer: TextWriter) : unit = writer.Close()
    let Dispose_ (writer: TextWriter) : unit = writer.Close()
    let ToString_ (writer: TextWriter) : string = writer.Contents()

module StringWriters =
    let private over (builder: System.Text.StringBuilder) =
        TextWriters.make (fun text -> builder.Append text |> ignore) ignore (fun () -> builder.ToString())

    let New_ () : TextWriter = over (System.Text.StringBuilder())
    let New_x (builder: System.Text.StringBuilder) : TextWriter = over builder
    let ToString_ (writer: TextWriter) : string = writer.Contents()

module StreamWriters =
    /// the file is made or emptied at once; what is written reaches it when flushed or closed
    let private over (path: string) (append: bool) : TextWriter =
        let path = Paths.GetFullPath_s path

        if append then
            Files.AppendAllText_ss path ""
        else
            Files.WriteAllText_ss path ""

        let pending = System.Text.StringBuilder()

        let flush () =
            if pending.Length > 0 then
                Files.AppendAllText_ss path (pending.ToString())
                pending.Clear() |> ignore

        TextWriters.make (fun text -> pending.Append text |> ignore) flush (fun () -> "System.IO.StreamWriter")

    let New_s (path: string) : TextWriter = over path false
    let New_sx (path: string) (append: bool) : TextWriter = over path append

/// characters taken one piece at a time: `More` gives the next piece, or null at the end
type TextReader =
    { mutable Piece: string
      mutable At: int
      More: unit -> string
      mutable Open: bool }

    interface System.IDisposable with
        member this.Dispose() = this.Open <- false

module TextReaders =
    let make (first: string) (more: unit -> string) : TextReader =
        { Piece = first
          At = 0
          More = more
          Open = true }

    /// whether there is a character at `At`
    let rec private ready (reader: TextReader) : bool =
        if not reader.Open then
            raise (System.ObjectDisposedException "Cannot read from a closed TextReader.")
        elif reader.At < reader.Piece.Length then
            true
        else
            match reader.More() with
            | null -> false
            | piece ->
                reader.Piece <- piece
                reader.At <- 0
                ready reader

    let Peek_ (reader: TextReader) : int =
        if ready reader then int reader.Piece.[reader.At] else -1

    let Read_ (reader: TextReader) : int =
        let next = Peek_ reader

        if next >= 0 then
            reader.At <- reader.At + 1

        next

    /// lines end with `\n`, `\r\n` or `\r`; null when nothing is left
    let ReadLine_ (reader: TextReader) : string =
        if not (ready reader) then
            null
        else
            let line = System.Text.StringBuilder()
            let mutable ended = false

            while not ended && ready reader do
                let start = reader.At
                let piece = reader.Piece
                let mutable at = start

                while at < piece.Length && piece.[at] <> '\n' && piece.[at] <> '\r' do
                    at <- at + 1

                line.Append(piece.Substring(start, at - start)) |> ignore
                reader.At <- at

                if at < piece.Length then
                    ended <- true
                    reader.At <- at + 1

                    if piece.[at] = '\r' && ready reader && reader.Piece.[reader.At] = '\n' then
                        reader.At <- reader.At + 1

            line.ToString()

    let ReadToEnd_ (reader: TextReader) : string =
        let rest = System.Text.StringBuilder()

        while ready reader do
            rest.Append(reader.Piece.Substring reader.At) |> ignore
            reader.At <- reader.Piece.Length

        rest.ToString()

    let Close_ (reader: TextReader) : unit = reader.Open <- false
    let Dispose_ (reader: TextReader) : unit = Close_ reader

module StringReaders =
    let New_s (text: string) : TextReader =
        if isNull text then
            nullArg "s"
        else
            TextReaders.make text (fun () -> null)

module StreamReaders =
    let New_s (path: string) : TextReader =
        TextReaders.make (Files.ReadAllText_s path) (fun () -> null)

module Consoles =
    /// how many of the bytes are whole characters: a last one that has only begun waits for its end
    let private whole (bytes: byte[]) =
        let rec back (k: int) =
            if k > 3 || k > bytes.Length then
                bytes.Length
            else
                let b = int bytes.[bytes.Length - k]

                if b &&& 0xC0 = 0x80 then
                    back (k + 1)
                else
                    let length = if b >= 0xF0 then 4 elif b >= 0xE0 then 3 elif b >= 0xC0 then 2 else 1
                    if length > k then bytes.Length - k else bytes.Length

        back 1

    /// Memory: [0] the iovec, [8] the bytes read, [128..] the bytes
    let private standardInput () : TextReader =
        let begun: byte[] ref = ref [||]

        let rec more () : string =
            Runtime.reserve (128 + 65536)
            Wasm.store32 0 128
            Wasm.store32 4 65536
            let count = if Wasm.fdRead 0 0 1 8 = 0 then Wasm.load32 8 else 0
            let bytes = Array.append begun.Value (Runtime.fromMemory 128 count)
            let length = if count = 0 then bytes.Length else whole bytes
            begun.Value <- Array.sub bytes length (bytes.Length - length)

            if length > 0 then Encodings.GetString_xii Utf8 bytes 0 length
            elif count = 0 then null
            else more ()

        TextReaders.make "" more

    let private standard (fd: int) =
        TextWriters.make (Runtime.write fd) ignore (fun () -> "System.IO.TextWriter")

    let private output = standard 1
    let private error = standard 2
    let private input = standardInput ()

    let get_Out_ () : TextWriter = output
    let get_Error_ () : TextWriter = error
    let get_In_ () : TextReader = input
    let ReadLine_ () : string = TextReaders.ReadLine_ input
    let Read_ () : int = TextReaders.Read_ input
