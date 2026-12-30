# How Raven learned to compile itself

The bootstrap took **about 11 days and 17 hours of accumulated session
time**, spread across November and December 2026. On December 30 we merged
a Raven implementation of the compiler library into `main`. On .NET 11,
that library rebuilt itself in **19 minutes 5 seconds** during the
integration run.

The [Raven implementation](../../../src/Raven.CodeAnalysis.Raven/) and the
[C# implementation](../../../src/Raven.CodeAnalysis/) live side by side.
We still maintain both. The C# compiler gives us a starting point for a
clean build and a reference for checking behavior.

## How long the port took

| Date in 2026 | Milestone |
| --- | --- |
| November 1 | [Started with text primitives](https://github.com/marinasundstrom/raven/commit/e552938809). The same C# tests exercised both implementations. |
| December 2 | [Reconciled changes from main](https://github.com/marinasundstrom/raven/commit/b6eefa27f6), including metadata contracts that had evolved during the port. |
| December 29 | [Recorded a successful self-build](https://github.com/marinasundstrom/raven/commit/af513e5e66). That snapshot had 2,869 Raven inputs and passed 7,744 shared cases across all three builds. |
| December 30 | [Merged the compiler library](https://github.com/marinasundstrom/raven/commit/033f4ed77) and [recorded the integrated results](https://github.com/marinasundstrom/raven/commit/060cdc423) with 3,038 Raven inputs and 21,317 shared cases. |

The session estimate comes from the work log for the bootstrap effort
through integrated validation. It includes builds, tests and time waiting
for them. It does not measure human effort or CPU time. The commit dates
span nearly 59 calendar days because the sessions were spread out. The
earlier development of the language and C# compiler predates this estimate.

## What rebuilt what

1. **Start with C#.** Build the original compiler and its command-line
   driver. Use them to compile the Raven source of the compiler library.
2. **Remove the seed from the compilation.** A small [C# host](../../../test/CompilerParity/Bootstrap/Program.cs)
   loads the resulting Raven library. It passes the same sources, references,
   compiler constants and embedded resource to that library. The host rejects
   a C# compiler library in its directory or a compiler reference in the inputs.
3. **Run the same tests again.** Replace the first Raven library in a copy
   of the test output with the one it built. The tests check which library
   they loaded. Only the differential tests need a separate reference to
   the C# implementation.

This boundary let us answer a precise question. Could the Raven compiler
library parse, bind and emit its own implementation without delegating to
the C# compiler? Yes. The driver, build host, generators and test runner
could stay in place while we answered it.

## Where the time went

We measured these steps on macOS arm64 with .NET SDK 11.0.100 at merge
`033f4ed77`. Each row is an observed duration from the build or test log.

| Step | Elapsed | Result |
| --- | ---: | --- |
| Test the C# implementation | 35 min 37 s | 21,317 passed |
| Compile the Raven library with the C# driver | 50 min | 1,994 tracked and 1,044 generated sources |
| Test the first Raven library | 36 min 5 s | 21,387 passed |
| Rebuild the library with Raven | 19 min 5 s | 7,815,168 bytes emitted |
| Test the self-built library | About 38 min | 21,387 passed |
| Repeat the portable rebuild to check reproducibility | About 25 min | Same normalized image |

The project build ran analyzers and produced debug information. The
self-build invoked the compilation API directly, used portable async state
machines and omitted the PDB. Machine load also varied. The timings cannot
tell us which implementation is faster. A benchmark needs the same work,
options, input paths and repeated measurements for each compiler.

## Performance gains during stabilization

The largest measured speedup came from a question an editor asks often.
Does this file have syntax errors? The C# workspace used to build a
compilation for the whole project to answer it. Once it could answer from
the syntax tree alone, the first query for a valid file in a 32-file project
went from **2.72 ms to 39 µs** on .NET 11, about **70 times faster**.

| Operation | Before | After | Change |
| --- | ---: | ---: | --- |
| [First syntax query for a valid file](../api/performance.md#workspace-syntax-diagnostics), C# | 1,470,220 B | 14,504 B | 99% fewer bytes allocated |
| Cached syntax query for a malformed file, C# | 512 B | 64 B | 87.5% fewer bytes allocated |
| [Apply a LINQ code fix](../api/performance.md#linq-code-fix-allocations) in a 16,447-character file, C# | 773,372 B | 739,806 B | 4.3% fewer bytes allocated |
| [Register 11 built-in analyzers](../api/performance.md#built-in-analyzer-registration) with one existing analyzer | 11 constructions in C# | 1 in each implementation | The existing analyzer was constructed once per registration pass |
| [Check cached friend assembly access](../api/performance.md#cached-friend-assembly-access) 100,000 times, Raven | 8,000,000 B | 0 B | Matched C# for both granted and denied access |

The [raw workspace measurements](../api/workspace-syntax-measurements.csv)
show why we tested repeated queries too. The first version of the faster
path more than doubled allocations for a cached malformed file, from 512 B
to 1,128 B. Reusing options and pragma information and skipping a sort for
a single diagnostic brought that down to 64 B.

These comparisons cover individual changes during the port. We still need
to compile the same projects with the pre-bootstrap and stabilized compilers
under identical conditions to measure the effect on full builds.

## What we learned

**A direct port makes useful regression tests.** A closure in
`SyntaxTriviaList.Remove` exposed a bug in how the .NET emitter captured a
struct receiver. It stored an address where the closure needed a value.
We reduced the failure to an escaping lambda, fixed both emitters and
verified the result in Debug and Release. Rewriting the Raven version to
avoid the closure would have left the bug in user programs.

**A green suite can depend on test order.** Fourteen markup tests failed
in isolation even after a full run passed. An earlier test could load an
ASP.NET Core dependency into the default context and hide a missing lookup.
Both macro loaders now check the exact assembly identity in isolated
framework contexts. The 14 tests passed alone on all three builds.

**Count the cases and check the inputs.** The extra 70 cases in each
Raven run compare the implementations directly. We matched names and
occurrence counts, then checked the source manifests separately. Even
matching reports would miss a file omitted from all three runs. The
[coverage audit](bootstrap-procedure.md#audit-the-test-sources-before-comparing-reports)
lists the 20 files outside the shared suite and why.

**A compiler can reproduce its own mistakes.** We checked for duplicate
type definitions independently of the binary comparison. With the same
source paths, two portable builds differed only in the PE timestamp and
module ID. Moving the checkout changed paths embedded in 26 method bodies.
Cross-directory reproducibility remains open.

## What comes next

The compiler runs on .NET, which remains the default output target. We
also tested native neoCLR output by varying which compiler built a library,
a forwarder and an application. All 27 combinations passed on the interpreter
and JIT. Running the compiler itself on neoCLR is a separate milestone.

Before freezing the C# seed, we need to review the [remaining warnings and
API differences](post-port-design-review.md), evaluate the [neoCLR compatibility
layer](bootstrap-procedure.md#5-build-the-compatibility-layer-before-freezing-c)
and meet the [release gates](../../testing/release-and-bootstrap-gates.md).

To repeat the experiment, run `scripts/test-compiler-self-build.sh` from the
repository root with the .NET 11 SDK. Follow the [self-build procedure](bootstrap-procedure.md#rebuild-the-compiler-library-with-itself-net-only)
and [compare the three test reports](bootstrap-procedure.md#compare-completed-parity-runs).
The [integration record](raven-port-progress.md#integrated-qualification-on-main-2026-12-30)
preserves the compiler hashes, fixture results and limits of the checks.
