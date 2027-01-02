/// fsz build <file.fs>... [-o app.wasm] [--wat]
/// fsz build --native <file.fs>... [-o app]     a native program with our own memory management, through LLVM
///                                              (--explain: each cell it makes, its rung and why; --explain=json)
///           --trust-proofs    what is proven is not checked again when the program runs
/// fsz check <file.fs>...      everything the back end cannot compile yet, most frequent first
///           --places          each place of each gap, not only the first
/// fsz dump  <file.fs>...      the typed tree the back end sees, one binding after the other
/// fsz run   <app.wasm>        on Wasmtime or Node
module internal FSharp.Zero.Wasm.Program

open System
open System.IO
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps
open FSharp.Zero.Wasm.Layout

[<NoEquality; NoComparison>]
type private Options =
    {
        Sources: string list
        Output: string
        Wat: bool
        Native: bool
        TrustProofs: bool
        /// say why the program has what it has at run time
        Explain: Explain.Format option
    }

let private usage () =
    eprintfn "usage: fsz build <file.fs>... [-o <app.wasm>] [--wat] [--trust-proofs]\n       fsz build --native <file.fs>... [-o <app>] [--trust-proofs] [--explain[=json]]\n       fsz check <file.fs>...   (--define:X and other options of the compiler are passed on)\n       fsz dump <file.fs>...\n       fsz run [--dir <directory>]... <app.wasm> [argument]..."
    2

let rec private parse (options: Options) (arguments: string list) =
    match arguments with
    | [] when not options.Sources.IsEmpty -> Some options
    | "-o" :: path :: rest -> parse { options with Output = path } rest
    | "--wat" :: rest -> parse { options with Wat = true } rest
    | "--native" :: rest -> parse { options with Native = true } rest
    | "--trust-proofs" :: rest -> parse { options with TrustProofs = true } rest
    | "--explain" :: rest -> parse { options with Explain = Some Explain.Text } rest
    | "--explain=json" :: rest -> parse { options with Explain = Some Explain.Json } rest
    | source :: rest when not (source.StartsWith "-") ->
        parse
            { options with
                Sources = options.Sources @ [ source ]
            }
            rest
    | _ -> None

/// the module of a checked program, and the compiler that made it; `computed` as in `Compile.Compiler`
let private compile
    (program: Frontend.Checked)
    (start: Compile.Start)
    (computed: int64 array option)
    (trusted: Collections.Generic.HashSet<string> option)
    (sites: Sites.Sites option)
    =
    let compiler =
        Compile.Compiler(program.Globals, ?computed = computed, ?trusted = trusted, ?sites = sites)

    let lowered =
        compiler.Program(program.Files, start)
        |> WasmGc.Pipeline.Lower.lowerModule
        |> WasmGc.Pipeline.UniqueLocals.uniqueModule

    compiler,
    { lowered with
        Functions =
            lowered.Functions
            |> List.map (
                WasmGc.Runtime.Locals.castJoinParams
                >> Unbox.functions lowered.Types
                >> WasmGc.Runtime.Locals.resolveLocals
            )
            // what the compiler made on its own has a site too; `_start` is left with the constants
            |> List.map (fun f ->
                match sites with
                | Some sites when f.Name <> "_start" -> { f with Body = sites.Mark(Range.range0, f.Body) }
                | _ -> f)
    }

let private write (path: string) complete =
    File.WriteAllBytes(path, complete |> WasmGc.Emit.Emit.emitModule |> WasmGc.Emit.Encoder.encodeModule)

/// writes a module that only the build needs, hands it to `run` and removes it
let private temporary complete (run: string -> 'T) =
    let path = Path.ChangeExtension(Path.GetTempFileName(), ".wasm")

    try
        write path complete
        run path
    finally
        File.Delete path

/// builds the guards as a module of their own and runs it: the build fails if one of them does not hold
let private guard (program: Frontend.Checked) =
    match temporary (snd (compile program Compile.Start.Guards None None None)) Engine.run with
    | Ok 0 -> true
    | Ok _ ->
        eprintfn "fsz: the guards of this program do not hold"
        false
    | Error reason ->
        eprintfn "fsz: the guards cannot run: %s" reason
        false

/// runs the module that computes the `Comptime` values and returns the scalars they are made of
let private evaluate (program: Frontend.Checked) : int64 array option =
    let scalars = ResizeArray<int64>()

    let read (line: string) =
        match line.IndexOf Comptime.Marker with
        | -1 -> printfn "%s" line
        | at ->
            // what the computation printed without ending the line
            printf "%s" (line.Substring(0, at))

            if scalars.Count <= Comptime.Limit then
                scalars.Add(Int64.Parse(line.AsSpan(at + 1), provider = Globalization.CultureInfo.InvariantCulture))

    let failed (reason: string) =
        eprintfn "fsz: %s" reason
        None

    match temporary (snd (compile program Compile.Start.Evaluate None None None)) (Engine.runReading read) with
    | Ok 0 when scalars.Count <= Comptime.Limit -> Some(scalars.ToArray())
    | Ok 0 -> failed $"the Comptime values consist of more than {Comptime.Limit} scalars"
    | Ok _ -> failed "a Comptime value could not be computed"
    | Error reason -> failed $"the Comptime values cannot be computed: {reason}"

let private report (m: range) (message: string) =
    eprintfn "%s(%d,%d): error: %s" m.FileName m.StartLine (m.StartColumn + 1) message

/// proves the contracts of the program's own files, and reports what it cannot; with `accesses`, the array accesses
/// that are proven to stay inside as well
let private prove (program: Frontend.Checked) (accesses: bool) =
    let own = [ for file, isLibrary in program.Files do if not isLibrary then file ]
    let failures, inside = Contracts.verify program.Globals accesses own

    for m, message in failures do
        report m message

    if failures.IsEmpty then Some inside else None

/// what `[<InPlace>]` promises, checked on the module the program became
let private inPlace (compiler: Compile.Compiler) complete =
    let marked = dict compiler.InPlace
    let names = [ for name, _ in compiler.InPlace -> name ]

    let failures =
        InPlace.check compiler.GrowsOnly names complete
        |> List.map (fun (name, what) -> marked[name], what)
        // each instance of a generic function is checked, and reports the same
        |> List.distinctBy (fun (v, what) -> v.Stamp, what)

    for v, what in failures do
        report v.Range $"`{v.DisplayName}` is [<InPlace>], but {what}"

    for v in compiler.MisplacedInPlace do
        report v.Range $"[<InPlace>] is for a function that is called by name, which `{v.DisplayName}` is not"

    failures.IsEmpty && compiler.MisplacedInPlace.IsEmpty

let private build (options: Options) =
    match Frontend.check options.Sources with
    | Error errors ->
        errors |> List.iter (eprintfn "%O")
        1
    | Ok program ->
        match prove program (options.TrustProofs && options.Native) with
        | None -> 1
        | Some inside ->
        try
            // an engine checks its arrays whatever was proven: only the native program can leave that out
            let trusted = if options.TrustProofs then Some inside else None
            // with `--explain` every allocation says where it comes from, which changes nothing else
            let explained = options.Explain |> Option.filter (fun _ -> options.Native)
            let sites = explained |> Option.map (fun format -> format, Sites.Sites())
            let compile computed trusted = compile program Compile.Start.Program computed trusted (Option.map snd sites)
            let compiler, complete = compile None trusted

            // the module is compiled again around the values the build computed
            let complete =
                if compiler.HasComptime then
                    evaluate program |> Option.map (fun values -> compile (Some values) trusted)
                else
                    Some(compiler, complete)

            match complete with
            | Some(compiler, complete) when inPlace compiler complete && (not compiler.HasGuards || guard program) ->
                if options.Native then
                    let explain emitted =
                        for format, sites in Option.toList sites do
                            Explain.report format sites options.Sources emitted complete

                    Native.build options.Output explain compiler.GrowsOnly complete
                else
                    let complete = Loops.selfTail complete
                    write options.Output complete

                    if options.Wat then
                        File.WriteAllText(Path.ChangeExtension(options.Output, ".wat"), WasmGc.Emit.Wat.moduleToWat complete)

                    0
            | _ -> 1
        with Unsupported(what, range) ->
            eprintfn "%s(%d,%d): fsz does not compile yet: %s" range.FileName range.StartLine (range.StartColumn + 1) what
            1

/// `run [--dir <directory>]... <module> [argument]...`: the program sees the working directory and what `--dir` names
let rec private run (directories: string list) (rest: string list) =
    match rest with
    | "--dir" :: directory :: more -> run (Path.GetFullPath directory :: directories) more
    | wasm :: arguments -> execute (Environment.CurrentDirectory :: List.rev directories) wasm arguments
    | [] -> usage ()

and private execute directories wasm arguments =
    match Engine.runIn directories wasm arguments with
    | Ok exitCode -> exitCode
    | Error reason ->
        eprintfn "fsz: %s" reason
        2

let private check (arguments: string list) =
    let everywhere, sources = arguments |> List.partition ((=) "--places")

    match Frontend.check sources with
    | Error errors ->
        errors |> List.iter (eprintfn "%O")
        1
    | Ok checkedProgram ->
        let proven = (prove checkedProgram false).IsSome
        let found = ResizeArray<string * range>()
        let survey range what = found.Add((what, range))

        try
            Compile.Compiler(checkedProgram.Globals, survey).Program(checkedProgram.Files, Compile.Start.Program)
            |> ignore
        with error ->
            found.Add(($"internal: {error.Message}", Range.range0))

        for what, places in found |> Seq.distinct |> Seq.groupBy fst |> Seq.sortByDescending (snd >> Seq.length) do
            let shown = if everywhere.IsEmpty then Seq.truncate 1 places else places

            printfn
                "%4d  %s  (%s)"
                (Seq.length places)
                what
                (String.concat " " [ for _, m in shown -> $"{Path.GetFileName m.FileName}:{m.StartLine}" ])

        let inPlace () =
            let compiler, complete = compile checkedProgram Compile.Start.Program None None None
            inPlace compiler complete

        if found.Count = 0 && proven && inPlace () then 0 else 1

let private dump (sources: string list) =
    let rec contents definitions =
        match definitions with
        | TMDefs definitions -> List.iter contents definitions
        | TMDefLet(TBind(v, body, _), _) -> printfn "let %s = %s" v.LogicalName (LayoutRender.showL (DebugPrint.exprL body))
        | TMDefDo(body, _) -> printfn "do %s" (LayoutRender.showL (DebugPrint.exprL body))
        | TMDefRec(bindings = bindings) ->
            for binding in bindings do
                match binding with
                | ModuleOrNamespaceBinding.Binding binding -> contents (TMDefLet(binding, Range.range0))
                | ModuleOrNamespaceBinding.Module(_, inner) -> contents inner
        | TMDefOpens _ -> ()

    match Frontend.check sources with
    | Error errors ->
        errors |> List.iter (eprintfn "%O")
        1
    | Ok checkedProgram ->
        for CheckedImplFile(contents = definitions), isLibrary in checkedProgram.Files do
            if not isLibrary then
                contents definitions

        0

[<EntryPoint>]
let main argv =
    match List.ofArray argv with
    | "build" :: rest ->
        match
            parse
                {
                    Sources = []
                    Output = ""
                    Wat = false
                    Native = false
                    TrustProofs = false
                    Explain = None
                }
                rest
        with
        | Some options ->
            let output = if options.Native then "app" else "app.wasm"
            build (if options.Output = "" then { options with Output = output } else options)
        | None -> usage ()
    | "check" :: (_ :: _ as sources) -> check sources
    | "dump" :: (_ :: _ as sources) -> dump sources
    | "run" :: rest -> run [] rest
    | _ -> usage ()
