# Compiler rebuild and parity measurements, 1 January 2027

## Building the Raven library with the C# driver

The isolated build took 42 minutes 9 seconds of compiler time, 71% less
than the historical run. MSBuild took 42 minutes 29 seconds overall.
Both runs used a Release C# driver, Debug Raven library, .NET 11, normal
analyzer settings, embedded core types, no documentation output and one
MSBuild worker. The new run used macOS arm64 and SDK 11.0.100.

| Revision | Compiler time | Warnings | Validation |
| --- | ---: | ---: | --- |
| Historical parity build, `b79d7ccaa` | 8,688.3 s | 4,259 | 12 focused checks passed |
| First rebuild, `60d8b2f51` | 3,683.1 s | 4,258 | Invalid output, 3 of 12 failed |
| Isolated rebuild, `41cbe3754` | 2,529.3 s | 4,258 | 14 focused checks passed |

The first rebuild referenced the seed's `GreenNode` and `SyntaxAnnotation`.
The runtime could not load an override of `GetSlot`. The compiler project
now requests `--no-compiler-references` to suppress implicit compiler and
standard macro references. The isolated library passed the assembly reference
check. A separate fix in `af1c0a779` prevents a redundant compile when an
unused Raven.Core path changes. The table counts a single compilation per row.

The branch indexed local declarations, reused reflection misses within each
PE module and narrowed traversal for invocation analyzers. The source set,
host references, cache warmth and machine load also varied. The time difference
cannot be assigned to any one change. Comparing warning counts by file, code
and message removed just one shadowing warning in `PEModuleSymbol.rvn`.

## Same Raven sources, two compiler implementations

The [direct API benchmark](performance.md#comparing-the-compiler-implementations)
used separate Debug implementations, 3,038 source files, 194 references and
one resource. Both hosts performed parsing, diagnostic binding and emission
with identical options. This omits workspace analyzers and uses portable async.
The original C# probe differed from the self-build probe only in the library
identity and isolation checks. Revision `4936faef5` makes this mode available
as `BenchmarkSeed`.

| Host in run order | Wall seconds | User CPU seconds | System CPU seconds | Peak RSS (GB) |
| --- | ---: | ---: | ---: | ---: |
| C# during parity | 3,368.95 | 2,126.38 | 1,488.82 | 4.53 |
| Raven self-build | 1,195.15 | 909.17 | 453.50 | 5.34 |
| C# repeat after parity | 1,195.14 | 1,048.19 | 308.97 | 5.68 |

The first C# run overlapped the parity suite for almost its entire duration.
The Raven run overlapped the end of parity. System swap usage exceeded 10 GB.
Peak RSS measures resident memory only. Both first runs reached a macOS peak
memory footprint of about 12 GB. The compiler hosts ran sequentially.

The repeat and self-build were effectively tied. The first run illustrates
how strongly contention can distort this comparison.

### Instrumented baseline

The [tracked pair](self-build/2027-01-01/summary.json) ran after the tests
finished, C# first. It used the same compiler sources and manifest as the
earlier runs. The [environment](self-build/2027-01-01/environment.json)
records the binaries in the parity directories. The C# binary was rebuilt
after the isolation commit and differs in build metadata from the earlier
saved seed used in the incremental probe. Each host completed 3,038 full
binding passes.

| Measure | C# | Raven |
| --- | ---: | ---: |
| Process elapsed | 1,082.51 s | 779.76 s |
| Process CPU, user + system | 1,243.74 s | 896.66 s |
| Read and parse | 14.90 s | 9.86 s |
| Bind and emit | 1,066.37 s | 768.97 s |
| Managed allocation, cumulative | 168.39 GB | 182.30 GB |
| Peak resident memory | 5.68 GB | 5.53 GB |

The self-build used 0.72 times the C# wall time in this pair. The earlier
tie, changing memory pressure and single measured order preclude a stable
speedup claim. Both comparisons met the goal of similar or better elapsed
time for Raven. The Raven implementation allocated 8.3% more managed bytes.
Trace allocation sites during binding and emission before tuning parsing.
The combined timer cannot distinguish binding from code generation.

## Correctness

The [release qualification](#release-qualification-2-january-2027) below supersedes these initial test results.

The first-generation suites ran on .NET 11. The C# run passed 21,375 of
21,376 tests. Its new assembly identity check ran separately and passed.
The Raven implementation passed 21,445 of 21,447 tests, including all 70
differential checks. Comparing TRX names with multiplicities across the
21,377 shared cases gave 21,375 common passes, one common failure and one
difference. Full parity remained open at measurement time.

- Both returned null instead of 7 for the null input in
  `NullableGenericMetadataExecutionTests.InferredNullableValueArgumentPreservesNullAndFallbackAtRuntime`.
- Only the Raven implementation rejected `Read<Length>()` with RAV1501 in
  `NativeSelfContractTests.ExplicitReceiverTypeSuppliesAssociatedPropertyResultType`.
  Check the associated-type witness handling added in C# revision `21082bd4b`.
  This checks neoCLR binding. No native interpreter or JIT ran.

The direct API outputs from both the first and instrumented pairs each contained
7,825,920 bytes. All four passed 29 of 31 focused tests when substituted into
separate copies of the Raven parity runner. The same two tests above failed
in each copy. Matching size and matching focused outcomes do not establish
binary reproducibility or full second-generation parity.

### Follow-up on the two failures

Commits `2b4fe7ef5` and `36e250762` addressed the associated-type and
nullable capture failures respectively. After rebuilding the Raven library,
the same 205 focused .NET 11 tests passed against each implementation,
including both failures and [mixed-arity lookup](performance.md#mixed-arities-in-metadata-namespaces).
This follow-up did not rerun the entire suite or execute a neoCLR image.

## Editing the same project

The [incremental probe](../../../tools/IncrementalDiagnosticsProbe/README.md)
verified 36 combinations of compiler, project size and edit before timing.
These are medians of five round averages in milliseconds per operation for
32 files. Roslyn compiled the equivalent C# sample. Both Raven implementations
compiled the same Raven sample.

| Operation | Roslyn | C# implementation | Raven implementation |
| --- | ---: | ---: | ---: |
| Cached query | 0.0065 | 0.0045 | 0.0041 |
| Syntax | 0.063 | 0.225 | 0.127 |
| Trivia | 0.338 | 2.718 | 2.254 |
| Body | 0.346 | 5.156 | 4.145 |
| Unknown name | 0.361 | 7.201 | 5.657 |
| API rename | 0.367 | 9.568 | 6.916 |

The Raven implementation was faster than the C# implementation on these
edits but still allocated 1.61 MB for trivia and 5.55 MB for an API rename
versus 1.59 MB and 5.36 MB respectively for the C# implementation. Compare
the [inputs](incremental-diagnostics/self-build/inputs.json),
[checks](incremental-diagnostics/self-build/checks.jsonl) and
[raw rounds](incremental-diagnostics/self-build/rounds.csv) for both project sizes.

Two C# stack samples during binding reached `PENamespaceSymbol.LookupType`
through member access and import lookup. Measure its locked linear member
scan and reflection fallback separately. Check overloaded names, arities and
late registrations before changing lookup. For interactive latency, isolate
why trivia edits still allocate over 1 MB even when diagnostics stay unchanged.

## Release qualification, 2 January 2027

The release run used an Apple M1 with 16 GB of RAM, macOS 27.0.1 arm64
and .NET SDK 11.0.100. The parity harness built a **Debug C# seed** and
a Debug Raven library with embedded core types, normal analyzers and no
documentation generation. The driver reports compiler elapsed time below.
These are single observations on a working machine. The 42 minute rebuild
above used a **Release C# seed**. Compare like configurations across releases.

| Raven sources | Compiler seconds | Warnings | Outcome |
| --- | ---: | ---: | --- |
| `ad88e0158` | 3,593.8 | 4,262 | Emitted library. Shared test project failed to compile against missing workspace APIs. |
| `53f221ef0` | 3,760.8 | 4,269 | Emitted library and compiled the shared test project. |

The second build includes TOML project evaluation, SDK resolution and package
metadata in the Raven workspace. The C# sources, shared test sources and
seed binary hashes were unchanged. We retained the C# TRX from the first run
and reran the Raven project after the workspace port. Neither the 167-second
difference nor the warning count establishes the cost of TOML support.
The original benchmark failures above have focused regression coverage for
nullable generic matching and neoCLR associated-property inference.

| .NET 11 test run | Passed | Failed | Skipped | Test duration |
| --- | ---: | ---: | ---: | ---: |
| C# at `ad88e0158` | 21,391 | 0 | 0 | 33 min 13 s |
| Raven at `53f221ef0` | 21,461 | 0 | 0 | 28 min 54 s |

The TRX comparison matched 21,391 shared test names with multiplicities
and identified 70 Raven-only cases. Test times exclude compilation and
cover different test counts. Use the [machine-readable record](self-build/2027-01-02/qualification.json)
for exact revisions, report hashes and compiler identities.

The C# driver also passed the .NET 10 EF Core and .NET 11 ASP.NET Core
sample checks and the managed debugger breakpoint check. A native-enabled
C# driver built the two assemblies in `test/MetadataFixtures/AssociatedPropertyDispatch`.
The neoCLR interpreter and JIT both executed the consumer successfully.
The JIT reported DAM2004 about reflection retention in dynamic dispatch.
This smoke test used a local runtime. The neoCLR release still needs its own
compiler build from the integrated Raven revision and SDK qualification.

### Repeating the measurements

From a fresh checkout with prerequisites installed, run the following in Bash.
Keep the log and both TRX files together. Record the driver's build duration
and warnings for `Raven.CodeAnalysis.Raven.rvnproj` separately from test
execution time. An up-to-date build that skips compilation has no rebuild time.

```bash
set -eo pipefail
export RAVEN_PARITY_RESULTS_DIR="$PWD/artifacts/compiler-parity/$(git rev-parse --short HEAD)"
mkdir -p "$RAVEN_PARITY_RESULTS_DIR"
scripts/test-compiler-parity.sh 2>&1 | tee "$RAVEN_PARITY_RESULTS_DIR/run.log"
dotnet run --project test/CompilerParity/CompareResults/CompareResults.csproj \
  -p:WarningLevel=0 -- "$RAVEN_PARITY_RESULTS_DIR/CSharp/results.trx" \
  "$RAVEN_PARITY_RESULTS_DIR/Raven/results.trx"
```

For the Release-seed build, use a separate checkout with generated sources
and no previously built Raven compiler library.

```bash
dotnet build src/Raven.Compiler/Raven.Compiler.csproj -c Release -f net11.0 -m:1 \
  -p:WarningLevel=0 -p:UseRavenCoreReference=false
dotnet build src/Raven.CodeAnalysis.Raven/Raven.CodeAnalysis.Raven.rvnproj -c Debug -m:1 \
  -p:WarningLevel=0 -p:RavenGenerateDocumentation=false \
  -p:RavenCompilerHost="$PWD/src/Raven.Compiler/bin/Release/net11.0/rvnc.dll"
```

For equivalent-work comparisons of CPU, elapsed time, managed allocations and
peak memory, use the [paired API benchmark](performance.md#comparing-the-compiler-implementations).
The parity harness does not collect those resource measurements.
