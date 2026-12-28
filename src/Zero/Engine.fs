/// Runs a compiled module: on Wasmtime if it is there, otherwise on Node with the WASI host shipped beside fsz.
/// `FSZ_ENGINE` picks one.
module internal FSharp.Zero.Wasm.Engine

open System
open System.Diagnostics
open System.IO

type private Engine =
    {
        Command: string
        /// the arguments that run a module which may see these directories, each under its own path
        Start: string list -> string -> string list -> string list
    }

let private engines =
    [
        {
            Command = "wasmtime"
            Start =
                fun directories wasm arguments ->
                    [ "run"; "-W"; "gc=y,function-references=y,exceptions=y"; "-S"; "inherit-env=y" ]
                    @ (directories |> List.collect (fun d -> [ "--dir"; $"{d}::{d}" ]))
                    @ wasm :: arguments
        }
        {
            Command = "node"
            Start =
                fun directories wasm arguments ->
                    [
                        "--no-warnings"
                        "--experimental-wasm-exnref"
                        Path.Combine(AppContext.BaseDirectory, "wasi.mjs")
                    ]
                    @ (directories |> List.collect (fun d -> [ "--dir"; d ]))
                    @ wasm :: arguments
        }
    ]

let private onPath (command: string) =
    let path = Environment.GetEnvironmentVariable "PATH" |> Option.ofObj
    let directories = (defaultArg path "").Split Path.PathSeparator
    directories |> Array.exists (fun d -> File.Exists(Path.Combine(d, command)) || File.Exists(Path.Combine(d, command + ".exe")))

/// the exit code of the program, or why nothing could run it.  With `output`, each line of standard output goes there
let private start
    (directories: string list)
    (wasm: string)
    (arguments: string list)
    (output: (string -> unit) option)
    : Result<int, string> =
    let wanted = Environment.GetEnvironmentVariable "FSZ_ENGINE" |> Option.ofObj

    let chosen =
        engines
        |> List.tryFind (fun e ->
            match wanted with
            | Some name -> e.Command = name
            | None -> onPath e.Command)

    match chosen with
    | None -> Error "no engine: install wasmtime or node, or set FSZ_ENGINE"
    | Some engine ->
        let start =
            ProcessStartInfo(engine.Command, UseShellExecute = false, RedirectStandardOutput = output.IsSome)

        for argument in engine.Start directories wasm arguments do
            start.ArgumentList.Add argument

        use started = Process.Start start |> nonNull

        match output with
        | Some line ->
            let mutable next = started.StandardOutput.ReadLine()

            while not (isNull next) do
                line (nonNull next)
                next <- started.StandardOutput.ReadLine()
        | None -> ()

        started.WaitForExit()
        Ok started.ExitCode

/// runs a program as a process of its own, which sees the given directories and no other file
let runIn (directories: string list) (wasm: string) (arguments: string list) : Result<int, string> =
    start directories wasm arguments None

/// runs what the build runs: no files, no arguments
let run (wasm: string) : Result<int, string> = start [] wasm [] None

let runReading (line: string -> unit) (wasm: string) : Result<int, string> = start [] wasm [] (Some line)
