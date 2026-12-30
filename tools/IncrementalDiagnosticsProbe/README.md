# Incremental diagnostics benchmark

Replay the same edit in [C#](Samples/Pricing.cs) and [Raven](Samples/Pricing.rvn).
The unchanged [C#](Samples/Invoice.cs) and [Raven](Samples/Invoice.rvn) callers
make it possible to spot a stale cross-file answer even when the edited file
looks correct. The default sizes are two source files and the same project
with 30 extra independent class declarations.

## Run on .NET 11

Use Python 3 and the .NET 11 SDK from the repository root. Start with
[the parity and self-build procedure](../../docs/compiler/architecture/bootstrap-procedure.md#rebuild-the-compiler-library-with-itself-net-only).
Supply the reference pack directory and the actual self-built DLL printed
by that run. Use the same reference pack for every compiler.

```sh
python3 tools/IncrementalDiagnosticsProbe/run.py \
  --refs "$HOME/.dotnet/packs/Microsoft.NETCore.App.Ref/11.0.0/ref/net11.0" \
  --compiler seed=src/Raven.CodeAnalysis/bin/Debug/net11.0/Raven.CodeAnalysis.dll \
  --compiler self=/absolute/path/to/self-build/Raven.CodeAnalysis.Raven.dll \
  --output artifacts/compiler-parity/edits-01
```

Choose a new output directory per run. Roslyn 5.9.0 is included by default.
Add `--no-roslyn` for Raven-only comparisons or repeat `--compiler label=path`
to compare compatible older builds. The probe builds against the selected
public API. If an older build predates that API, it needs a matching harness.
The driver checks the copied DLL against the requested file. Verify the
provenance of each input separately. The assembly name alone cannot tell a
first-generation Raven library from one built by Raven itself.

Use `--verify-only` for correctness, `--files 2 --cases syntax api` to
isolate a failure, or `--rounds 20 --edits 50` for a longer memory run.
Edit counts must be even so each round returns to the original text.

## What must hold after an edit

Each replay starts with `Invoice.Amount(5)` returning 10, applies one
change, then undoes it. Both calls after the repair must return 10 again.

| Case | Change | Query and expected result |
| --- | --- | --- |
| `cached` | None | Repeat clean document diagnostics |
| `syntax` | Delete the right operand of multiplication | Parse diagnostics report Raven `RAV1000` or C# `CS1525` |
| `trivia` | Add a space | No diagnostics, same value |
| `body` | Change the multiplier from 2 to 3 | No diagnostics, value changes to 15 |
| `error` | Replace a parameter use with an unknown name | Raven `RAV0103` or C# `CS0103` in the edited method |
| `api` | Rename the method without updating its caller | Raven `RAV0117` or C# `CS0117` in the unchanged invoice file |

Verification runs before timing in separate processes. For each of the
three states the probe checks the document result against the explicit
expectation, the workspace project compilation and a new compilation
parsed from the same source strings. It checks the source text, diagnostic
ID, severity, span and message. Both compilations must reject invalid input
at emission. The probe executes both successful images in collectible load
contexts. The runner compares the Raven implementations directly. C# has
its own diagnostic messages and source positions.

A mismatch stops the run before timing. Preserve the failing case, reduce
it to a shared regression test and fix the relevant compiler layer.
An old compiler can fail a newly introduced expectation. Compare only
the cases that pass for every selected version and report exclusions.

## Reading the evidence

- `inputs.json` identifies the machine architecture, SDK, selected workloads
  and hashes of the compilers, reference pack, samples and harness.
- `checks.jsonl` records the original, edited and repaired observations.
  A null value means emission had to fail.
- `rounds.csv` contains one row per round. Wall and process CPU times are
  microseconds per operation. Allocated bytes cover all managed threads.
  Collection counts and Raven binding passes are totals for the round.
  Binding counters require a compiler built with `RAVEN_INSTRUMENTATION`.
  Blank counters are unavailable. A zero from an uninstrumented build
  cannot establish that no binding took place.
- `liveBefore` and `liveAfter` are managed byte estimates after forced
  collections outside the timed interval. `rssBefore` and `rssAfter`
  sample the process working set. Neither is peak memory. A positive
  delta in a short run does not demonstrate a leak. Check for continued
  growth over many rounds and inspect retained objects.

The Release probe starts one process per compiler, size and case, with
four logical processors, workstation GC and tiered compilation disabled.
It warms the query and runs six warmup operations. Each of five default
rounds measures six alternating edits and repairs or 500 cached queries.
The summary reports medians of round averages. The timing includes text
replacement, workspace update, query and a diagnostic expectation check.
Fresh compilation, emission, execution and forced collections are excluded.
Repeat in a quiet environment and compare like build configurations.

The Raven probe calls the public workspace syntax or document diagnostics
API. Roslyn uses the current document's syntax tree or semantic model.
These exercise compiler work behind editor requests. The language server
also handles scheduling, cancellation, mapping, analyzers and publication.
Test those separately with the headless harness and client traces.
Keep macros and other language-specific costs in separate workloads.
