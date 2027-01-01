# AGENTS.md

How we work is written down once, in the compiler repository: **https://github.com/fsharp-wasm/fsharp-wasm/blob/develop/AGENTS.md**. Read it first; it applies here. What matters most:

- Work on the branch **`fsharp-zero`** (here, in `fsharp-wasm` and in `fsharp-wasm-core`, the maintainer, 2026-12-23 and -24). Another team works on `fsharp-wasm`: nothing is merged into its `develop` or `main` that could get in their way; a
  change to the old compiler that fsz needs lives on the branch `fsharp-zero` there, which the submodule pins. `develop` and `main` take changes only on the maintainer's go; never rewrite pushed history.
- Author and committer **Sascha Dewald** (the git identity of the machine), with the `Co-Authored-By` trailer.
- Do not write it twice: look for what exists first. What a compiled program gets is in `fsharp-wasm-core`, for both compilers; `src/Zero/prelude/` holds what is close to the machine and what differs between the front ends ([docs/zero.md](docs/zero.md), "One base library").
- Claims are measured and dated; answers to the maintainer are in German; code, comments and commits in English.
- Nothing outward-facing (deploy, release, pull request, issue) without his go.
- Order of the work (the maintainer, 2026-12-25): self-compilation first (`tests/zero/self.sh` counts what is missing), then the Lean features, which he would rather see sooner than later.
- The memory manager of native programs is reference counting placed by the compiler, after the maintainer's notes (2026-12-26): [docs/memory.md](docs/memory.md) says what is built, [docs/zero-gc.md](docs/zero-gc.md) where it goes (2026-12-31). The language on top of F# (`.fsz`): [docs/language.md](docs/language.md).

This repository: **fsharp-zero**, an F#-compatible compiler without C# and without .NET, with WebAssembly GC and native ahead-of-time output, and Lean features. It started from the `develop` branch of
[fsharp-wasm/fsharp](https://github.com/fsharp-wasm/fsharp), our fork of [dotnet/fsharp](https://github.com/dotnet/fsharp). Goal, measured state and plan: [docs/zero.md](docs/zero.md).

- Build: `./build/build.sh -c Release`. Gates of our own: `tests/zero/run.sh` (language features), `tests/zero/resources.sh` (the resource texts under `FSZ`), `tests/zero/wasm/run.sh` (`ENGINES=native` for native programs, with `FSZ_RC_CHECK=1` under valgrind), `tests/zero/wasm/sandbox.sh`, `tests/zero/wasm/libraries.sh` and `tests/zero/wasm/graphics.sh` (fsz, the back end from the typed tree; [docs/zero.md](docs/zero.md)), and `tests/zero/bench/run.py --gate` (what native programs allocate, reuse and walk).
- **F# stays F#**: a program that is valid F# keeps its meaning here. A test that passes on .NET is never changed to pass here.
- Upstream is taken in by merge (`git merge upstream/main`), so that pinned commits keep their SHAs. Upstream's licence (MIT) and headers stay.
- Upstream's GitHub workflows were removed (they schedule agents and publish packages); CI of our own is added when there is something to gate.

Upstream's guidance on the compiler's code is in [.github/copilot-instructions.md](.github/copilot-instructions.md).
