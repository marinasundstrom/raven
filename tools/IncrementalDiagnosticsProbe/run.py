"""Replay paired workspace edits with one compiler and one workload per process."""
import argparse
import csv
import hashlib
import json
import os
from pathlib import Path
import platform
from statistics import median
import subprocess
import tempfile

tool = Path(__file__).resolve().parent
scenarios = ("cached", "syntax", "trivia", "body", "error", "api")


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def build(label, library, work):
    output = work / label
    option = "-p:UseRoslyn=true" if library is None else f"-p:CompilerPath={library}"
    subprocess.run(["dotnet", "build", str(tool), "-c", "Release", "-p:WarningLevel=0",
                    "--artifacts-path", str(output / "artifacts"), "-o", str(output / "bin"),
                    option], check=True)
    binary = output / "bin" / (library.name if library else "Microsoft.CodeAnalysis.CSharp.dll")
    if library and digest(binary) != digest(library):
        raise RuntimeError(f"Unexpected compiler in {output}")
    return binary


def replay(binary, refs, scenario, size, args, verify=False):
    command = ["dotnet", str(binary.parent / "IncrementalDiagnosticsProbe.dll"),
               str(refs), scenario, str(size), "verify" if verify else str(args.rounds), str(args.edits)]
    result = subprocess.run(command, stdout=subprocess.PIPE, text=True, check=True,
                            env=dict(os.environ, DOTNET_PROCESSOR_COUNT="4", DOTNET_gcServer="0",
                                     DOTNET_TieredCompilation="0"))
    if verify:
        steps = [json.loads(line) for line in result.stdout.splitlines()]
        if len(steps) != 3:
            raise RuntimeError(f"Incomplete verification for {binary}, {scenario}, {size}")
        return steps
    rows = list(csv.DictReader(result.stdout.splitlines()))
    if len(rows) != args.rounds:
        raise RuntimeError(f"Incomplete run for {binary}, {scenario}, {size}")
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--refs", type=Path, required=True, help=".NET reference pack directory")
    parser.add_argument("--compiler", action="append", default=[], metavar="LABEL=DLL")
    parser.add_argument("--no-roslyn", action="store_true")
    parser.add_argument("--verify-only", action="store_true", help="skip timing after verifying all edits")
    parser.add_argument("--files", type=int, nargs="+", default=[2, 32])
    parser.add_argument("--cases", choices=scenarios, nargs="+", default=scenarios)
    parser.add_argument("--rounds", type=int, default=5)
    parser.add_argument("--edits", type=int, default=6, help="even number of operations per edit round")
    parser.add_argument("--output", type=Path, required=True, help="new directory for raw data")
    args = parser.parse_args()
    refs = args.refs.resolve()
    if not (refs / "System.Runtime.dll").is_file():
        parser.error("--refs must contain System.Runtime.dll")
    if min(args.files) < 2 or args.rounds < 1 or args.edits < 2 or args.edits % 2:
        parser.error("Use at least two files, one round and a positive even edit count")
    compilers = {} if args.no_roslyn else {"roslyn": None}
    for spec in args.compiler:
        label, _, path = spec.partition("=")
        if not label.replace("-", "").replace("_", "").isalnum() or label in compilers:
            parser.error(f"Invalid or duplicate label {label}")
        if not Path(path).is_file():
            parser.error(f"Missing compiler {path}")
        compilers[label] = Path(path).resolve()
    if not compilers:
        parser.error("Select at least one compiler")

    args.output.mkdir(parents=True)
    with tempfile.TemporaryDirectory() as tmp:
        binaries = {name: build(name, lib, Path(tmp)) for name, lib in compilers.items()}
        manifest = {
            "sdk": subprocess.check_output(["dotnet", "--version"], text=True).strip(),
            "system": [platform.system(), platform.release(), platform.machine()],
            "cases": args.cases, "files": args.files, "rounds": args.rounds, "edits": args.edits,
            "references": {p.name: digest(p) for p in sorted(refs.glob("*.dll"))},
            "compilers": {name: [p.name, digest(p)] for name, p in binaries.items()},
            "sources": {str(p.relative_to(tool)): digest(p) for p in
                        sorted([*tool.glob("*.cs"), *tool.glob("*.csproj"), tool / "run.py",
                                *tool.glob("Samples/*.cs"), *tool.glob("Samples/*.rvn")])},
        }
        (args.output / "inputs.json").write_text(json.dumps(manifest, indent=2) + "\n")
        # Run correctness in disposable processes. Never time a broken replay.
        with (args.output / "checks.jsonl").open("w") as checks:
            for size in args.files:
                for scenario in args.cases:
                    baseline = None
                    for name, binary in binaries.items():
                        print(f"Checking {name} {size} {scenario}", flush=True)
                        steps = replay(binary, refs, scenario, size, args, verify=True)
                        print(json.dumps(dict(compiler=name, files=size, case=scenario, steps=steps)),
                              file=checks, flush=True)
                        if compilers[name] is not None:
                            if baseline is not None and steps != baseline:
                                raise RuntimeError(f"Raven implementations disagree for {scenario}, {size} files")
                            baseline = steps
        if args.verify_only:
            return

        with (args.output / "rounds.csv").open("w", newline="") as raw:
            writer = csv.writer(raw, lineterminator="\n")
            print("compiler files case | median wall us | median CPU us | median bytes | live delta B")
            for size in args.files:
                for scenario in args.cases:
                    for name, binary in binaries.items():
                        rows = replay(binary, refs, scenario, size, args)
                        if raw.tell() == 0:
                            writer.writerow(["compiler", "files", "case", *rows[0]])
                        for row in rows:
                            writer.writerow([name, size, scenario, *row.values()])
                        raw.flush()
                        values = [median(float(r[k]) for r in rows) for k in ("wallUs", "cpuUs", "allocatedBytes")]
                        live = int(rows[-1]["liveAfter"]) - int(rows[0]["liveBefore"])
                        print(f"{name} {size} {scenario} | {values[0]:.2f} | {values[1]:.2f} | "
                              f"{values[2]:.0f} | {live:+d}", flush=True)


if __name__ == "__main__":
    main()
