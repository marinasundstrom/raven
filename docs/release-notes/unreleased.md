# Raven release preview

This release brings the C# and Raven implementations of the compiler closer
together. Both compile the same Raven sources, including the compiler itself.
.NET remains the default target.

## Compiler fixes

- On .NET, matching a nullable generic value against `T` now takes the
  fallback branch when the value is null. Previously the match could return
  null even when the fallback supplied a value.
- Both compilers resolve constructor shorthand inside builder-backed
  collections. In `let people: ImmutableList<Person> = [.("Ada")]`, the
  compiler uses `Person` to select the constructor. Collections that use
  an implicit array conversion keep that behavior.
- Imported .NET methods with names such as `get_Count` and `op_Read` are
  available for calls and completion when they are ordinary methods.
- C# projects can reference Raven.Core and Raven.CodeAnalysis together
  without conflicting public definitions of the fallback attribute for
  closed hierarchies. Rebuild both libraries together when building from source.
- On neoCLR, the Raven-written compiler now infers associated property types
  from explicit receiver type arguments. Constrained interface property calls
  and matches with a `Never` arm preserve the expected result type.

## Project files and verification

Both compiler workspaces now open [TOML projects](../compiler/project-system.md#opening-a-toml-project)
with linked sources, project references and package declarations. TOML and
MSBuild projects use the same neoCLR SDK resolver.

On .NET 11, both implementations passed all **21,391 shared tests**. The
Raven implementation also passed 70 additional checks. Neither suite skipped
a test. A separate neoCLR smoke test built two assemblies and exercised
interface property dispatch across them under both the interpreter and JIT.

## Building the compiler

Building the Raven-written compiler with the C# compiler took **42 minutes
9 seconds**, down from **2 hours 24 minutes 48 seconds** in the historical
run. Both builds used .NET 11 with analyzers enabled. The newer build isolates
the compiler from implicit seed references. The compiler also reuses local
declaration lookups and avoids unnecessary analyzer work. Several inputs and
machine conditions changed between runs, so the 71% reduction describes this
workload as a whole.

A separate benchmark asked how long each implementation took to compile the
same 3,038 Raven files directly through the compiler API. It excluded workspace
analyzers. The figures below come from one instrumented pair on macOS Arm64.

| Measure | C# implementation | Raven implementation |
| --- | ---: | ---: |
| Elapsed time | 18 min 3 s | 13 min 0 s |
| CPU time | 20 min 44 s | 14 min 57 s |
| Total managed allocations | 168.39 GB | 182.30 GB |
| Peak resident memory | 5.68 GB | 5.53 GB |

An earlier pair finished within a second of each other at about 20 minutes.
The Raven implementation allocated 8.3% more managed memory in the instrumented
pair. The timings varied with machine load and run order. These comparisons
measure two implementations of Raven compiling Raven source.

Repeated metadata lookups also allocate less. In a benchmark of 20,000
unsuccessful lookups after warmup, allocations fell from 1.28 MB in C# and
2.08 MB in Raven to just the 40 bytes used by the timer in each run.
Incremental editing measurements showed mixed results for latency.

See the [rebuild measurements](../compiler/api/compiler-rebuild.md) and
[lookup and editing benchmarks](../compiler/api/performance.md#repeated-pe-namespace-misses)
for methodology, limitations and raw results.
