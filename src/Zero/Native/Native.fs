/// A native program: the module as LLVM IR with our runtime, compiled and linked by clang
module internal FSharp.Zero.Wasm.Native

open System
open System.Diagnostics
open System.IO

let private clang (arguments: string list) =
    let start = ProcessStartInfo("clang", UseShellExecute = false)

    for argument in arguments do
        start.ArgumentList.Add argument

    try
        use started = Process.Start start |> nonNull
        started.WaitForExit()
        started.ExitCode
    with :? ComponentModel.Win32Exception ->
        eprintfn "fsz: a native build needs clang"
        1

/// writes `output` and, next to it, the IR it was made from; `explain` says what the program pays for at run time
let build (output: string) (explain: bool) (growsOnly: Collections.Generic.HashSet<int>) (wmod: WasmGc.Core.AST.WModule) : int =
    let runtime = File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "native", "runtime.ll"))
    let { Llvm.Ir = ir; Llvm.Missing = missing; Llvm.Cycles = cycles } = Llvm.emit runtime growsOnly wmod

    if explain then
        if cycles.IsEmpty then
            printfn "cycle collector: none, no value of this program can reach itself"
        else
            printfn "cycle collector: watches what can reach itself, one way round each:"
            cycles |> List.iter (printfn "  %s")

    let source = output + ".ll"

    // `FSZ_RC_CHECK`: every cell comes from `malloc` and goes back to it, so that a memory checker (valgrind) sees a
    // use after a free, which the pools would hide
    let ir =
        if String.IsNullOrEmpty(Environment.GetEnvironmentVariable "FSZ_RC_CHECK") then
            ir
        else
            ir.Replace("@heap.pooled = internal constant i1 true", "@heap.pooled = internal constant i1 false")

    File.WriteAllText(source, ir)

    if not missing.IsEmpty then
        let calls = String.concat ", " missing
        eprintfn "fsz: warning: not there natively yet, and fails when the program calls it: %s" calls

    clang [ "-O2"; "-Wno-override-module"; source; "-o"; output; "-lm" ]
