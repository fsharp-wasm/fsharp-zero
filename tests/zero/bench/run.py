#!/usr/bin/env python3
"""The memory benchmarks: each folder here is one load, written in F#, Rust, Go and OCaml with the same data structures,
so that what is compared is the memory management and not a library.

    tests/zero/bench/run.py [load]...            a Markdown table: best wall time of FSZ_BENCH_RUNS (5) runs, peak memory
    tests/zero/bench/run.py --gate [load]...     the native programs of fsz allocate, reuse and walk as recorded in stats.json
    tests/zero/bench/run.py --update [load]...   records what they do now

F# runs under .NET (JIT and Native AOT), as a native program of fsz and as WebAssembly GC.  Needs
`./build/build.sh -c Release` once and clang; what else is not installed (rustc, go, ocamlopt, node, wasmtime) is left
out.  All ways of running a load must print the same, or the run fails.  `server` also reports how long its requests
took: the 99.9th percentile and the longest, which is what a pause looks like.
"""
import json, os, re, shutil, subprocess, sys, tempfile, time
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
DOTNET = os.environ.get("DOTNET") or shutil.which("dotnet") or "dotnet"
FSZ = [DOTNET, ROOT / "src/Zero/bin/Release/net10.0/fsz.dll"]
RUNS = int(os.environ.get("FSZ_BENCH_RUNS", "5"))
STATS = HERE / "stats.json"
PROJECT = """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net10.0</TargetFramework>
    <InvariantGlobalization>true</InvariantGlobalization>
  </PropertyGroup>
  <ItemGroup><Compile Include="main.fs" /></ItemGroup>
</Project>
"""


def call(*command, cwd=None):
    done = subprocess.run(list(map(str, command)), capture_output=True, text=True, cwd=cwd)
    if done.returncode:
        sys.exit(f"{' '.join(map(str, command))}\n{done.stdout}{done.stderr}")


def fsharp(out):
    (out / "main.fsproj").write_text(PROJECT)
    call(DOTNET, "build", out / "main.fsproj", "-c", "Release", "-v", "q", "-o", out / "jit")
    return [DOTNET, out / "jit" / "main.dll"]


def aot(out):
    call(DOTNET, "publish", out / "main.fsproj", "-c", "Release", "-r", "linux-x64", "-p:PublishAot=true", "-v", "q",
         "-o", out / "aot")
    return [out / "aot" / "main"]


def native(out):
    call(*FSZ, "build", "--native", out / "main.fs", "-o", out / "fsz")
    return [out / "fsz"]


def wasm(out):
    call(*FSZ, "build", out / "main.fs", "-o", out / "app.wasm")
    return [*FSZ, "run", out / "app.wasm"]


def rust(out):
    call("rustc", "-C", "opt-level=3", "-C", "codegen-units=1", "--edition", "2024", "-A", "warnings", out / "main.rs",
         "-o", out / "rust")
    return [out / "rust"]


def go(out):
    call("go", "build", "-o", out / "go", out / "main.go")
    return [out / "go"]


def ocaml(out):
    call("ocamlopt", "-O3", "-I", "+unix", "unix.cmxa", "main.ml", "-o", "ocaml", cwd=out)
    return [out / "ocaml"]


# name in the table, what it needs on PATH, how it is built, its environment
WAYS = [
    (".NET 10 JIT", None, fsharp, {}),
    (".NET 10 AOT", "clang", aot, {}),
    ("fsz native", "clang", native, {}),
    ("fsz WasmGC, node", "node", wasm, {"FSZ_ENGINE": "node"}),
    ("fsz WasmGC, wasmtime", "wasmtime", wasm, {"FSZ_ENGINE": "wasmtime"}),
    ("Rust", "rustc", rust, {}),
    ("Go", "go", go, {}),
    ("OCaml", "ocamlopt", ocaml, {}),
]


def measure(command, env):
    """wall seconds, peak resident MB, stdout, stderr"""
    with tempfile.TemporaryFile() as out, tempfile.TemporaryFile() as err:
        start = time.perf_counter()
        child = subprocess.Popen(list(map(str, command)), env={**os.environ, **env}, stdout=out, stderr=err)
        _, status, usage = os.wait4(child.pid, 0)
        wall = time.perf_counter() - start
        out.seek(0), err.seek(0)
        if status:
            sys.exit(f"{command}: exit {os.waitstatus_to_exitcode(status)}\n{err.read().decode()}")
        return wall, usage.ru_maxrss // 1024, out.read(), err.read().decode()


def copied(load, temp):
    for source in load.glob("main.*"):
        shutil.copy(source, temp)
    return Path(temp)


def table(loads):
    print("| load | run as | wall | peak memory | requests: p99.9 / longest |\n| --- | --- | ---: | ---: | ---: |")
    for load in loads:
        with tempfile.TemporaryDirectory() as temp:
            out, expected = copied(load, temp), None
            for label, needs, build, env in WAYS:
                if needs and not shutil.which(needs):
                    continue
                command = build(out)
                runs = [measure(command, env) for _ in range(RUNS)]
                expected = expected or runs[0][2]
                if any(r[2] != expected for r in runs):
                    sys.exit(f"{load.name}, {label}: another output than {WAYS[0][0]}")
                # the latencies of the run with the shortest longest request: the machine's own hiccups are left out
                latencies = [tuple(map(int, m.groups())) for r in runs if (m := re.search(r"latency (\d+) (\d+)", r[3]))]
                pause = "{} / {} µs".format(*min(latencies, key=lambda l: l[1])) if latencies else ""
                print(f"| `{load.name}` | {label} | {min(r[0] for r in runs):.2f} s | {max(r[1] for r in runs)} MB | {pause} |",
                      flush=True)


def counts(load):
    """what the native program did with memory, which is the same in every run"""
    with tempfile.TemporaryDirectory() as temp:
        out = copied(load, temp)
        err = measure(native(out), {"FSZ_RC_STATS": "1"})[3]
    found = re.search(r"rc: (\d+) allocated, (\d+) reused, (\d+) freed, (\d+) live", err)
    walked = re.search(r"cycles: (\d+) walked", err)
    return {"allocated": int(found[1]), "reused": int(found[2]), "live": int(found[4]),
            "walked": int(walked[1]) if walked else 0}


def gate(loads, update):
    recorded = json.loads(STATS.read_text()) if STATS.exists() else {}
    failed = 0
    for load in loads:
        now = counts(load)
        if update:
            recorded[load.name] = now
        before = recorded.get(load.name)
        # a few more cells are the digits of a printed time; a reuse lost or a walk grown is not
        worse = before is None or now["live"] > 0 or now["allocated"] > before["allocated"] + 16 \
            or now["reused"] < before["reused"] - 16 or now["walked"] > before["walked"] * 1.05
        failed += worse
        print(f"  {'FAIL' if worse else 'ok  '}  {load.name:10} {now}" + (f"  was {before}" if worse else ""))
    if update:
        STATS.write_text(json.dumps(recorded, indent=2, sort_keys=True) + "\n")
    print(f"{len(loads) - failed} passed, {failed} failed")
    sys.exit(1 if failed else 0)


arguments = [a for a in sys.argv[1:] if not a.startswith("--")]
loads = sorted(d for d in HERE.iterdir() if d.is_dir() and (d / "main.fs").exists() and (not arguments or d.name in arguments))
call(DOTNET, "build", ROOT / "src/Zero/fsz.fsproj", "-c", "Release", "-v", "q")
if "--gate" in sys.argv or "--update" in sys.argv:
    gate(loads, "--update" in sys.argv)
else:
    table(loads)
