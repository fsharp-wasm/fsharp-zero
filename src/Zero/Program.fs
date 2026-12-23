/// fsz build <file.fs>... [-o app.wasm] [--wat]
/// fsz check <file.fs>...      everything the back end cannot compile yet, most frequent first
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
    }

let private usage () =
    eprintfn "usage: fsz build <file.fs>... [-o <app.wasm>] [--wat]\n       fsz check <file.fs>...   (--define:X and other options of the compiler are passed on)\n       fsz dump <file.fs>...\n       fsz run <app.wasm>"
    2

let rec private parse (options: Options) (arguments: string list) =
    match arguments with
    | [] when not options.Sources.IsEmpty -> Some options
    | "-o" :: path :: rest -> parse { options with Output = path } rest
    | "--wat" :: rest -> parse { options with Wat = true } rest
    | source :: rest when not (source.StartsWith "-") ->
        parse
            { options with
                Sources = options.Sources @ [ source ]
            }
            rest
    | _ -> None

/// the module of a checked program, and the compiler that made it; `computed` as in `Compile.Compiler`
let private compile (program: Frontend.Checked) (start: Compile.Start) (computed: int64 array option) =
    let compiler = Compile.Compiler(program.Globals, ?computed = computed)

    let lowered =
        compiler.Program(program.Files, start)
        |> WasmGc.Pipeline.Lower.lowerModule
        |> WasmGc.Pipeline.UniqueLocals.uniqueModule

    compiler,
    { lowered with
        Functions =
            lowered.Functions
            |> List.map (WasmGc.Runtime.Locals.castJoinParams >> WasmGc.Runtime.Locals.resolveLocals)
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
    match temporary (snd (compile program Compile.Start.Guards None)) Engine.run with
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

    match temporary (snd (compile program Compile.Start.Evaluate None)) (Engine.runReading read) with
    | Ok 0 when scalars.Count <= Comptime.Limit -> Some(scalars.ToArray())
    | Ok 0 -> failed $"the Comptime values consist of more than {Comptime.Limit} scalars"
    | Ok _ -> failed "a Comptime value could not be computed"
    | Error reason -> failed $"the Comptime values cannot be computed: {reason}"

let private build (options: Options) =
    match Frontend.check options.Sources with
    | Error errors ->
        errors |> List.iter (eprintfn "%O")
        1
    | Ok program ->
        try
            let compiler, complete = compile program Compile.Start.Program None

            // the module is compiled again around the values the build computed
            let complete =
                if compiler.HasComptime then
                    evaluate program
                    |> Option.map (Some >> compile program Compile.Start.Program >> snd)
                else
                    Some complete

            match complete with
            | Some complete when not compiler.HasGuards || guard program ->
                write options.Output complete

                if options.Wat then
                    File.WriteAllText(Path.ChangeExtension(options.Output, ".wat"), WasmGc.Emit.Wat.moduleToWat complete)

                0
            | _ -> 1
        with Unsupported(what, range) ->
            eprintfn "%s(%d,%d): fsz does not compile yet: %s" range.FileName range.StartLine (range.StartColumn + 1) what
            1

let private run (wasm: string) =
    match Engine.run wasm with
    | Ok exitCode -> exitCode
    | Error reason ->
        eprintfn "fsz: %s" reason
        2

let private check (sources: string list) =
    match Frontend.check sources with
    | Error errors ->
        errors |> List.iter (eprintfn "%O")
        1
    | Ok checkedProgram ->
        let found = ResizeArray<string * range>()
        let survey range what = found.Add((what, range))

        try
            Compile.Compiler(checkedProgram.Globals, survey).Program(checkedProgram.Files, Compile.Start.Program)
            |> ignore
        with error ->
            found.Add(($"internal: {error.Message}", Range.range0))

        for what, places in found |> Seq.distinct |> Seq.groupBy fst |> Seq.sortByDescending (snd >> Seq.length) do
            let _, first = Seq.head places
            printfn "%4d  %s  (%s:%d)" (Seq.length places) what (Path.GetFileName first.FileName) first.StartLine

        if found.Count = 0 then 0 else 1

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
                    Output = "app.wasm"
                    Wat = false
                }
                rest
        with
        | Some options -> build options
        | None -> usage ()
    | "check" :: (_ :: _ as sources) -> check sources
    | "dump" :: (_ :: _ as sources) -> dump sources
    | [ "run"; wasm ] -> run wasm
    | _ -> usage ()
