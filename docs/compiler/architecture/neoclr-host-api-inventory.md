# .NET dependencies for a neoCLR compiler host

Start with the [member inventory](dotnet-apis.tsv). It lists the .NET APIs
referenced by the Raven-written compiler, including overloads, example callers
and the areas that use them. The [bootstrap procedure](bootstrap-procedure.md)
keeps .NET as the default during stabilization. This is planning work for the
portable compiler. No shim, bridge dependency or source rewrite is selected.

## What to build first

The proposed first native test takes source text in memory, parses it and
compares tokens, spans and diagnostics with the .NET run. Then bind a small
program using supplied references and compare symbol identity, inferred types
and diagnostics. Use the same input on both hosts. A first executable also
requires the [separate assembly library](#separate-assembly-library).

The order below follows dependencies. Risk estimates reflect differences in
observable behavior. Counts are distinct calling methods across **all** areas
in this snapshot, including generated code. They measure reach, not execution
frequency. The candidate API names come from neoCLR `System.Runtime` source at
`007fece56`, under `runtime/System.Runtime/src/System.Runtime/System`. They
still need native contract tests.

| Priority and risk | .NET use | neoCLR candidate and required check |
| --- | --- | --- |
| First parse · high | `String` (1,916), `Char`, spans, ranges and `SourceText` | `String.rvn` indexes graphemes. Preserve UTF-16 offsets with an explicit source buffer or offset conversion. For `a🙂e\u0301`, check length 5 in UTF-16 units, the next token's offset, span slicing and edits inside surrogate pairs. Run `SourceTextTests.GetTextReader_LowSurrogateOffset_RewindsToHighSurrogate`. |
| First parse · high | `StringBuilder` (743), including `Lexer.ParseNumber` calling `Append(char)` | `Text/StringBuilder.rvn` exposes string append and UTF-8 byte limits. Verify character accumulation, escaping, malformed literals and invariant numeric parsing. Avoid per-character string allocation. |
| First parse · high | `ImmutableArray<T>` (2,246), builders, `List<T>` (619) | Use `MutableList<T>` backed by `ArrayList<T>` during construction. Evaluate `ImmutableList<T>` or owned arrays at publication. Test default versus empty, ordering, snapshot isolation, sharing and builder reuse. A read-only view over a mutable list alone cannot guarantee snapshot isolation. |
| First parse · high | `Nullable<T>` (1,079), `IDisposable` (1,111), exception paths | Use `Optional` for absence, `Result` for recoverable failure and `Disposable.Dispose` with guaranteed cleanup. Check present zero, missing tokens, early returns, failed reads and exactly-once disposal. Preserve parser recovery and diagnostic locations. |
| First bind · high | `Dictionary<K,V>` (467), `HashSet<T>` (389), `ReferenceEquals` and string comparers | `Map.Find` returns Optional. Use `MutableMap.TryAdd` for duplicate checks and `Set` for replacement. Check missing versus stored defaults, reference identity for nodes, ordinal name lookup and hash consistency. Native HashSet iterators snapshot their contents. |
| First bind · high | `ConcurrentDictionary<K,V>` (226), `Monitor` (65), `Interlocked` (89), `ImmutableInterlocked.GetOrAdd` | Establish atomic publication, reentrancy, visibility and retry after failure before sharing caches. Verify `WorkspaceSnapshotTests.ConcurrentReadersShareOneFacadePerSnapshot` and concurrent semantic setup. An ordinary map cannot provide these guarantees. |
| First bind · high | `BigInteger` (4), `Int128`, `Decimal` in constant evaluation | Check signed limits, intermediate precision, overflow diagnostics and culture-independent conversions. Few callers can still change program meaning. Verify native support before choosing a numeric library or compiler helper. |
| First bind · medium | `Enumerable` (863), delegates and iterators | Compare `Linq/Operators.rvn` Filter, Map and Any with Where, Select and Any. Verify laziness, ordering, indexed overloads, short circuiting and iterator disposal. Preserve single enumeration on hot paths. |
| Workspace · high | `CancellationToken` (127), `Task.FromResult` and asynchronous work | Evaluate `Concurrency/Cancellation.rvn` and `Concurrency/Tasks/Tasks.rvn`. Return an explicit cancellation outcome, separate from a diagnostic or an absent model. Run `DocumentSemanticContractTests.CanceledQueriesStopBeforeCompiling` and retry after cancellation. |
| Host integration · high | `File`, `Path`, streams, encoding, environment and assembly discovery | Keep a host service for paths and discovery. Evaluate `IO/FileInputStream.Open` and its result-based reads. Test missing files, permissions, partial reads, BOMs, cancellation and cleanup. An in-memory test can supply inputs directly. |
| Tooling · review by caller | `Type`, reflection, regex, XML, JSON and loader services | Inspect consumers individually. For syntax inspection consider generated node information. Isolate macro/plugin loading and project configuration behind host contracts. Dynamic lookups need source review. |

## Project loading on a native host

The later workspace port adds .NET host dependencies outside the measurement
snapshot below. MSBuild project evaluation uses Microsoft.Build and
MSBuildLocator. NuGet resolution uses JsonDocument for assets, XDocument for
manifests, XmlWriter for temporary projects and ProcessStartInfo with redirected
streams to run dotnet restore. Keep this workflow behind the project service.
A first native compiler can accept resolved source files and references
without implementing MSBuild or spawning the .NET SDK.

For a native project loader, preserve separate compile references, plugin
implementations, private plugin dependencies and analyzer paths. Check the
same dependency graph with and without a missing private assembly. A native
resolver can report failure through Result. Keep package selection and
restore outside parsing, binding and the assembly reader. See the
[.NET host behavior](../workspace-snapshots.md#global-package-cache-and-restore-on-the-net-host).

## Separate assembly library

Track neoCLR assembly input and output as an independent library project with
reader and writer APIs usable from both compiler hosts. Its scope includes
image encoding, metadata tables, signatures, reference identity and method
bodies. The importer converts reader data to shared Raven symbols. The
neoCLR emitter consumes symbols and lowered code and creates its own output
handles. Test a producer, independent reader and separately compiled consumer,
including malformed input and interpreter/JIT execution. See
[metadata ownership](../metadata-backend-boundaries.md).

Keep System.Reflection.Metadata, Reflection.Emit, MetadataLoadContext and
Mono.Cecil uses in the evidence so each caller can be accounted for. A .NET
emitter dependency does not imply a neoCLR standard library requirement.
The selected output backend and the platform running the compiler are
independent choices. Prioritize a minimal reference reader alongside binding
and the writer when moving to executable output.

## Evidence and limits

The snapshot combines the .NET 11 self-build at `0b8c9fe37` with the 43-input
workspace component at `281dd5325`. The latter assembly is named
`Raven.CodeAnalysis.Tests.dll` for internal visibility and contains the Raven
component, without the C# test cases. The full library had SHA-256
`7d38f49f035607b41bf950dc5a8cdd21c769b22b28f2e6b54eec950758acd169` and the
component `1724b7021a7b341b9f63e73a6ec27e75fd2f3623569589da6b9edf1085bf7dee`.

| References | Types | Members | Members with a direct caller |
| --- | ---: | ---: | ---: |
| .NET shared framework | 479 | 1,885 | 1,833 |
| Other assemblies (Mono.Cecil and MetadataLoadContext) | 66 | 207 | 204 |

Of the framework members, 557 have an Analysis or Workspace caller. Another
521 have callers exclusively in CodeGen or Backend. Review the rest by caller
before assigning ownership. Areas are conservative hints from containing
types and namespaces. Review includes many root-level compiler classes.
Metadata means no direct instruction operand was found. Type rows describe
type references, so their caller counts exclude indirect use in signatures.

## Refresh during porting

Run the [inventory tool](../../../tools/CompilerApiInventory/Program.cs) from
the repository root after a validated build. Use a single complete compiler
assembly when available. For incremental work append the compiled Raven
component paths in dependency order. Keep the C# reference scan separate.

```bash
dotnet run --project tools/CompilerApiInventory -p:WarningLevel=0 -- \
  artifacts/compiler-api-inventory \
  src/Raven.CodeAnalysis.Raven/bin/Debug/net11.0/Raven.CodeAnalysis.Raven.dll
git diff --no-index docs/compiler/architecture/dotnet-apis.tsv artifacts/compiler-api-inventory/apis.tsv
```

1. Inspect added signatures in `apis.tsv`. Find every calling method in the
   local `callers.tsv` by assembly, type and member. Count distinct callers
   across overloads when updating the table. Generic arguments use CLI
   parameter positions. Property accessors appear as methods.
2. Record the caller, portable or platform owner, native revision, semantic
   difference and parity test for each new dependency family. Give semantic
   risks priority over frequency. Revisit mappings when either BCL changes.
3. Refresh the checked-in TSV, counts and input revisions together at a
   qualified checkpoint. Keep the detailed caller list in artifacts.

The tool reads metadata without executing the compiler. Later inputs replace
earlier top-level type bodies by name. Metadata rows conservatively include
references from every input. Framework classification uses the running .NET
shared framework directory, so scan with the matching runtime. Other external
assemblies are labeled Package. No transitive dependency analysis, reflective
string lookup, runtime frequency measurement or native execution is implied.
