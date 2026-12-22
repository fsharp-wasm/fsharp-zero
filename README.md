# fsharp-zero

An F#-compatible compiler without C# and without .NET, with WebAssembly GC output, and Lean features. **Early: the compiler still runs on .NET.** The first feature here is a [termination check](docs/lean.md).

Started on 2026-12-22 from [fsharp-wasm/fsharp](https://github.com/fsharp-wasm/fsharp), our fork of [dotnet/fsharp](https://github.com/dotnet/fsharp) (MIT, see [License.txt](License.txt)).
Goal, measured state and plan: [docs/zero.md](docs/zero.md). The WebAssembly GC backend lives in [fsharp-wasm](https://github.com/fsharp-wasm/fsharp-wasm) today.
