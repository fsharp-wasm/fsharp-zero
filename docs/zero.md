# fsharp-zero: goal, measured state, plan

Dated 2026-12-22. Measured on linux-x64 in one cloud container; nothing here was run on another platform.

## Goal

F#-compatible, no C#, two outputs: WebAssembly GC and native ahead-of-time code.

**Open decision** — what "no C#" covers:

| reading | consequence |
| --- | --- |
| no C# sources in our tree | nearly done: `src/` has none; 34 test files and 3 other `.cs`/`.csproj` files are left |
| no C#-facing features in the language and FSharp.Core | NuGet interop suffers; "compatible with F#" then means the language and FSharp.Core only |
| no .NET at all | native output is WasmGC precompiled (Wasmtime, Rust); NativeAOT and the IL backend go away; the compiler runs on .NET until it compiles itself |

## Measured

**Base.** F# 11 (preview 3 labels), 35 commits ahead of and 534 behind `dotnet/fsharp` `main`. A trial merge has 241 conflicts: 209 are modify/delete (directories we removed), 32 are real.

**fsharp-wasm today** (`3cf4a32`, Fable `8617cba4`, core `78572d7`, fsc `32789a21`): builds with 0 errors with the patched `fsc`, QuickTest 843 of 843.
Without the patched `fsc` it does not build (the backend uses `if!` / `while!`). The programs it compiles are type-checked by the **stock** NuGet `FSharp.Compiler.Service 43.12.100`,
not by our fork (the DLL the CLI loads is byte-identical to the package): the fork's extensions are not available to user programs.

**Fable 6.0.0-beta.4** (F# 11):

- Merging it into our Fable `develop`: 13 content conflicts, 692 modify/delete (targets we removed), 2 rename/delete.
- Building the backend against the official package: 45 errors in the first project (our `Language.WasmGc` and `ICompilerCore` patches are missing). Later projects were not reached.

**Coupling.** `Bcl`, `Builder`, `Emit`, `Ir`, `Patterns` (9 416 lines) refer to Fable in 3 lines. `Transforms` (11 181 lines, 26 files opening Fable or FCS) consumes the Fable AST.

**NativeAOT** (.NET SDK 11.0.101, F# 11) publishes, then fails at run time; the only build-time sign is the IL warnings for FSharp.Core:

| works | throws |
| --- | --- |
| `sprintf "%s"`, `$"{x}"`, `string`, `%A` of record and list, `Map`, `Seq`, `task` | `sprintf "%d"`, `"%.3f"`, `"%d %d"`, `$"%.2f{x}"`, `failwithf "%d"` (`NotSupportedException`: `MakeGenericMethod` in `PrintfImpl`); quotations (`InvalidOperationException`) |

**WasmGC to native** (Wasmtime 51.0.0). A module of the current compiler (857 bytes, no imports; 200 rounds of building a 2 000-node tree) precompiles to an ELF `.cwasm` with the same result.
The `.cwasm` needs the Wasmtime runtime; it is not a standalone executable.

| run | time |
| --- | --- |
| Node 22.24.0 (V8), three runs | 0.06–0.07 s |
| Wasmtime, `collector=null` (frees nothing) | 0.09 s |
| Wasmtime, `collector=copying` | 0.23 s |
| Wasmtime, `collector=drc` (default) | 2.0 s |

One allocation-heavy kernel, single runs for Wasmtime: a direction, not a benchmark.

## Plan

Each step keeps what works working: the old path stays until the new one passes the same suites.

1. **F# 11 here**: merge `dotnet/fsharp`, resolve the 32 conflicts, build, run the compiler's tests.
2. **Fable 6 as the bridge**: port the WasmGC patches onto it, beside the current pin. Gate: the 20 suites of fsharp-wasm, with the differential run against .NET.
3. **NativeAOT**: make format strings trim-safe (lower them at compile time, or a `PrintfImpl` without `MakeGenericMethod`).
4. **Without Fable**: a WasmGC backend in this compiler, from the optimised typed tree, beside `IlxGen`. It reuses `Ir`, `Emit`, `Patterns`, `Builder`; differential tests against the Fable path; Fable is removed at parity.
   This gives one type checker for everything (our extensions then work in user programs), and F#'s own inlining and SRTP resolution.
5. **Native without .NET** (if that reading is chosen): WasmGC precompiled with Wasmtime, with the collector chosen by measurement on real programs.
