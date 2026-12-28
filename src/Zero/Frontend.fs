/// The front end is the compiler of this repository, as it is: parse and check, then take the typed tree.
module internal FSharp.Zero.Wasm.Frontend

open System
open System.IO
open FSharp.Compiler
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree

/// The reference assemblies the checker still needs while FSharp.Core is the one built for .NET
let private references () =
    let root =
        match Environment.GetEnvironmentVariable "DOTNET_ROOT" with
        | null
        | "" -> Path.GetFullPath(Path.Combine(Runtime.InteropServices.RuntimeEnvironment.GetRuntimeDirectory(), "..", "..", ".."))
        | root -> root

    let version = Environment.Version

    let pack =
        Directory.GetDirectories(Path.Combine(root, "packs", "Microsoft.NETCore.App.Ref"), $"{version.Major}.{version.Minor}.*")
        |> Array.maxBy (fun d -> Version((Path.GetFileName d).Split('-').[0]))

    [
        yield typeof<list<int>>.Assembly.Location
        yield! Directory.GetFiles(Path.Combine(pack, "ref", $"net{version.Major}.{version.Minor}"), "*.dll")
    ]

[<NoEquality; NoComparison>]
type Checked =
    {
        Globals: TcGlobals
        /// in compilation order, each with whether it belongs to the library
        Files: (CheckedImplFile * bool) list
    }

/// Checks the prelude and the sources as one program; the errors are the compiler's own.  An argument that starts
/// with `--` is an option of the compiler (`--define:X`, `--checknulls+`)
let check (arguments: string list) : Result<Checked, FSharpDiagnostic list> =
    let options, sources =
        arguments |> List.partition (fun a -> a.StartsWith("--", StringComparison.Ordinal))

    let prelude =
        Directory.GetFiles(Path.Combine(AppContext.BaseDirectory, "prelude"), "*.fs")
        |> Array.sort
        |> List.ofArray

    let files = prelude @ List.map Path.GetFullPath sources
    let checker = FSharpChecker.Create(keepAssemblyContents = true)

    let arguments =
        [|
            // for a program and the files it shares with other compilers: this is fsz
            yield "--define:FSZ"
            yield "--noframework"
            yield "--targetprofile:netcore"
            yield "--target:exe"
            yield "--optimize-"
            yield "--nowarn:988" // a prelude file has no entry point of its own
            for r in references () -> $"-r:{r}"
            yield! options
            yield! files
        |]

    let results =
        checker.GetProjectOptionsFromCommandLineArgs(Path.GetFullPath "zero.fsproj", arguments)
        |> checker.ParseAndCheckProject
        |> Async.RunSynchronously

    let errors =
        [
            for d in results.Diagnostics do
                if d.Severity = FSharpDiagnosticSeverity.Error then
                    d
        ]

    if errors.IsEmpty then
        let g, _, imports, checkedFiles = results.TypedImplementationFiles
        let amap = imports.GetImportMap()

        // as the compiler's own back end does first: a mutable local that a closure captures becomes a reference cell
        let lowered =
            use _ = UseDiagnosticsLogger DiscardErrorsLogger
            checkedFiles |> List.map (LowerLocalMutables.TransformImplFile g amap)
        Result.Ok
            {
                Globals = g
                Files = lowered |> List.mapi (fun i file -> file, i < prelude.Length)
            }
    else
        Result.Error errors
