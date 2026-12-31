#!/usr/bin/env python3
"""The memory baseline: every program of this folder under .NET, as a native program of fsz and as WebAssembly GC.

    tests/zero/bench/run.py [name]...      needs ./build/build.sh -c Release once, clang, Node 22+, Wasmtime if on PATH

Prints a Markdown table: the best wall time of `FSZ_BENCH_RUNS` (5) runs and the largest peak resident set. The outputs
of all ways of running a program must agree, or the run fails.
"""
import os, shutil, subprocess, sys, tempfile, time
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
DOTNET = os.environ.get("DOTNET", "dotnet")
FSZ = ROOT / "src/Zero/bin/Release/net10.0/fsz.dll"
RUNS = int(os.environ.get("FSZ_BENCH_RUNS", "5"))
PROJECT = """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup><OutputType>Exe</OutputType><TargetFramework>net10.0</TargetFramework></PropertyGroup>
  <ItemGroup><Compile Include="{source}" /></ItemGroup>
</Project>
"""


def build(*command):
    done = subprocess.run([DOTNET, *map(str, command)], capture_output=True, text=True)
    if done.returncode:
        sys.exit(done.stdout + done.stderr)


def measure(command, env):
    start = time.perf_counter()
    child = subprocess.Popen(list(map(str, command)), env={**os.environ, **env}, stdout=subprocess.PIPE)
    out = child.stdout.read()
    _, status, usage = os.wait4(child.pid, 0)
    if status:
        sys.exit(f"{command}: exit {os.waitstatus_to_exitcode(status)}")
    return time.perf_counter() - start, usage.ru_maxrss // 1024, out


def ways(source, out):
    """how to run the program, after building it"""
    name = source.stem
    (out / f"{name}.fsproj").write_text(PROJECT.format(source=source))
    build("build", out / f"{name}.fsproj", "-c", "Release", "-v", "q", "-o", out / "net")
    build(FSZ, "build", "--native", source, "-o", out / "native")
    build(FSZ, "build", source, "-o", out / "app.wasm")
    yield ".NET 10 (JIT)", [DOTNET, out / "net" / f"{name}.dll"], {}
    yield "fsz native", [out / "native"], {}
    for engine in ["node", "wasmtime"]:
        if shutil.which(engine):
            yield f"fsz WasmGC, {engine}", [DOTNET, FSZ, "run", out / "app.wasm"], {"FSZ_ENGINE": engine}


build("build", ROOT / "src/Zero/fsz.fsproj", "-c", "Release", "-v", "q")
print("| program | run as | wall | peak memory |\n| --- | --- | ---: | ---: |")
for source in sorted(HERE.glob("*.fs")):
    if sys.argv[1:] and source.stem not in sys.argv[1:]:
        continue
    with tempfile.TemporaryDirectory() as temp:
        expected = None
        for label, command, env in ways(source, Path(temp)):
            runs = [measure(command, env) for _ in range(RUNS)]
            expected = expected or runs[0][2]
            if any(out != expected for _, _, out in runs):
                sys.exit(f"{source.stem}, {label}: another output than .NET")
            print(f"| `{source.stem}` | {label} | {min(r[0] for r in runs):.2f} s | {max(r[1] for r in runs)} MB |", flush=True)
