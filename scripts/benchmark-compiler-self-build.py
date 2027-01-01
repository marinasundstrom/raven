#!/usr/bin/env python3
"""Compare already-built compiler implementations on one MSBuild manifest."""

import argparse
import hashlib
import json
import os
import platform
import statistics
import subprocess
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
PARITY = ROOT / "test/CompilerParity"


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def fingerprint(manifest):
    # The manifest contains paths, not contents. Include generated files too.
    result = hashlib.sha256(manifest.read_bytes())
    items = json.loads(manifest.read_bytes())["Items"]
    for group in ("Compile", "ReferencePath", "EmbeddedResource"):
        for item in items[group]:
            result.update(bytes.fromhex(digest(Path(item["FullPath"]))))
    return result.hexdigest()


def measure(command, report):
    # .NET reports zero PeakWorkingSet64 on macOS. Collect the individual
    # child's peak, not the cumulative maximum across all benchmark runs.
    start = time.perf_counter()
    usage = None
    with subprocess.Popen(command, cwd=ROOT) as child:
        if platform.system() in ("Darwin", "Linux"):
            _, status, usage = os.wait4(child.pid, 0)
            child.returncode = os.waitstatus_to_exitcode(status)
        if child.wait():
            raise subprocess.CalledProcessError(child.returncode, command)
    wall = time.perf_counter() - start
    row = json.loads(report.read_text())
    row["processSeconds"] = wall
    if usage is not None:
        row["peakWorkingSetBytes"] = usage.ru_maxrss * (1 if platform.system() == "Darwin" else 1024)
        row["userSeconds"] = usage.ru_utime
        row["systemSeconds"] = usage.ru_stime
    return row


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("manifest", type=Path)
    parser.add_argument("--rounds", type=int, default=1)
    parser.add_argument("--raven-first", action="store_true")
    args = parser.parse_args()
    if args.rounds < 1:
        parser.error("--rounds must be positive")
    manifest = args.manifest.resolve()
    parent = ROOT / "artifacts/compiler-parity"
    parent.mkdir(parents=True, exist_ok=True)
    run = Path(tempfile.mkdtemp(prefix="benchmark.", dir=parent))
    print(f"Benchmark directory: {run}", flush=True)
    inputs = fingerprint(manifest)
    hosts = {"CSharp": "Raven.CodeAnalysis.dll", "Raven": "Raven.CodeAnalysis.Raven.dll"}
    hashes = {}
    for host, library in hosts.items():
        source = PARITY / host / "bin/Debug/net11.0"
        hashes[host] = digest(source / library)
        subprocess.run([
            "dotnet", "build", PARITY / "Bootstrap/Raven.CompilerBootstrap.csproj",
            "-p:WarningLevel=0", f"-p:BenchmarkSeed={host == 'CSharp'}",
            f"-p:BootstrapCompilerDirectory={source}", "-o", run / host,
        ], cwd=ROOT, check=True)
        if digest(run / host / library) != hashes[host]:
            raise RuntimeError(f"Unexpected {host} compiler copy")

    def capture(*command):
        return subprocess.check_output(command, cwd=ROOT, text=True).strip()

    info = {
        "revision": capture("git", "rev-parse", "HEAD"),
        "dirty": bool(capture("git", "status", "--porcelain")),
        "sdk": capture("dotnet", "--version"),
        "platform": platform.platform(),
        "compilerSha256": hashes,
        "inputsSha256": inputs,
        "parity": "not run",
    }
    (run / "inputs.json").write_bytes(manifest.read_bytes())
    (run / "environment.json").write_text(json.dumps(info, indent=2))
    order = list(hosts)
    if args.raven_first:
        order.reverse()
    results = []
    for number in range(1, args.rounds + 1):
        for host in order:
            prefix = f"{number}-{host}"
            report = run / f"{prefix}.json"
            row = measure([
                "dotnet", run / host / "Raven.CompilerBootstrap.dll", run / "inputs.json",
                run / f"{prefix}.dll", report,
            ], report)
            if fingerprint(run / "inputs.json") != inputs:
                raise RuntimeError("Compiler inputs changed during benchmark")
            results.append({"round": number, **row})
        order.reverse()

    seconds = {
        host: statistics.median(row["processSeconds"] for row in results
                                if row["host"] == Path(library).stem)
        for host, library in hosts.items()
    }
    ratio = seconds["Raven"] / seconds["CSharp"]
    summary = {"medianSeconds": seconds, "ravenOverCSharp": ratio, "runs": results}
    (run / "summary.json").write_text(json.dumps(summary, indent=2))
    print(f"Raven / C# elapsed time: {ratio:.3f}. Parity requires a separate run.")


if __name__ == "__main__":
    main()
