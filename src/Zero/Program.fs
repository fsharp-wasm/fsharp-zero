/// fsz build <file.fs>... [-o app.wasm] [--wat]
module internal FSharp.Zero.Wasm.Program

open System
open System.IO
open FSharp.Zero.Wasm.Layout

[<NoEquality; NoComparison>]
type private Options =
    {
        Sources: string list
        Output: string
        Wat: bool
    }

let private usage () =
    eprintfn "usage: fsz build <file.fs>... [-o <app.wasm>] [--wat]"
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

let private build (options: Options) =
    match Frontend.check options.Sources with
    | Error errors ->
        errors |> List.iter (eprintfn "%O")
        1
    | Ok checkedProgram ->
        try
            let lowered =
                Compile.Compiler(checkedProgram.Globals).Program(checkedProgram.Files)
                |> WasmGc.Pipeline.Lower.lowerModule
                |> WasmGc.Pipeline.UniqueLocals.uniqueModule

            let complete =
                { lowered with
                    Functions =
                        lowered.Functions
                        |> List.map (WasmGc.Runtime.Locals.castJoinParams >> WasmGc.Runtime.Locals.resolveLocals)
                }

            File.WriteAllBytes(options.Output, complete |> WasmGc.Emit.Emit.emitModule |> WasmGc.Emit.Encoder.encodeModule)

            if options.Wat then
                File.WriteAllText(Path.ChangeExtension(options.Output, ".wat"), WasmGc.Emit.Wat.moduleToWat complete)

            0
        with Unsupported(what, range) ->
            eprintfn "%s(%d,%d): fsz does not compile yet: %s" range.FileName range.StartLine (range.StartColumn + 1) what
            1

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
    | _ -> usage ()
