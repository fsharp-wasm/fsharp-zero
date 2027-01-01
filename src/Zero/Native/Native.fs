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

/// writes `output` and, next to it, the IR it was made from; `explain` is told what was emitted
let build
    (output: string)
    (explain: Llvm.Emitted -> unit)
    (growsOnly: Collections.Generic.HashSet<int>)
    (wmod: WasmGc.Core.AST.WModule)
    : int =
    let runtime = File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "native", "runtime.ll"))
    let emitted = Llvm.emit runtime growsOnly wmod
    let { Llvm.Ir = ir; Llvm.Missing = missing } = emitted
    explain emitted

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
