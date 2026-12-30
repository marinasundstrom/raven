# Workspace snapshots

A `Solution` is an immutable snapshot. Editing a project or document produces
a new solution. Call `Workspace.TryApplyChanges` with that solution to publish
it. The solution must belong to the same workspace and host services.
Applying the current instance again succeeds without raising an event.

Within one snapshot, concurrent lookups of a project or document ID return
the same object. Its parent links always lead back to that snapshot. A new
solution has its own project and document objects, even if an unchanged
document shares its text and syntax tree with the previous solution.
Compare versions to detect edits across snapshots. Use the event kind and
IDs to distinguish additions and removals, since the version helpers require
the entity to exist in both snapshots.

These guarantees concern concurrent readers of an immutable snapshot.
Hosts should coordinate edits when publishing a new current solution.

A project enumerates documents in the order stored in `ProjectInfo.Documents`.
The workspace uses that order when constructing compilation syntax trees.
Fresh document IDs therefore preserve the order of native metadata definitions
and the numbering of generated state machines and closures across project loads.

## Converting and persisting workspaces

`ToRavenWorkspace` takes the current snapshot of an `AdhocWorkspace`.
It reuses immutable project data, including project references, target
frameworks, options, document IDs and versions. The destination uses its
own host services and project and document objects. The two workspaces
publish edits independently. Conversion does not reload files from disk.

`RavenWorkspace.Create` selects the SDK and default framework. Framework
references are resolved during project loading when the project needs
them. Adding a project in memory does not inject the host reference pack.

`SaveDocument` resolves a relative path against the current directory.
`EnableFileWatching` watches Raven sources under the directories of projects
with paths. Dispose its return value to stop watching. File notifications
can arrive more than once. A source that disappears or cannot be read
during a change notification is skipped.

## Incremental compilation

A workspace keeps separate caches for builds and analysis. A project can reuse
a compilation when its version and the compilations of its dependencies still
match. Adding a reference to the same project ID again leaves the solution
unchanged. A reference cycle fails before a new compilation is published.

The cache publishes a compilation together with the document versions and
dependency snapshots that produced it. If rebuilding fails, the next request
compares edits with the last successful build. Removing a project drops both
cached compilations. Metadata reuse remains subject to the selected target
and runtime contracts.

## Document semantic queries

`GetSemanticModelAsync` and `GetExpandedSyntaxRootAsync` resolve a workspace
document by ID in the current solution. The syntax tree and project come
from that same snapshot. A removed document returns null even when another
file has identical content. Detached solutions use their own project settings,
references and generators. Cancellation is checked before compilation and
again before acquiring the model.

For mixed local macro files, the default model uses the consumer projection.
Pass an authored position to select the model for a macro declaration. Use
nodes from the resulting model's syntax tree for symbol queries.

## Document diagnostics

`Workspace.GetDocumentSyntaxDiagnostics` reads parse errors from the selected
document's authored syntax tree. It applies the project's severity and suppression
policy without building dependencies, running generators or partitioning local
macros. A circular project reference therefore does not block syntax feedback.
The public compilation-level syntax query still requires a tree owned by that
compilation.

`Workspace.GetDocumentDiagnostics` uses the project's analysis compilation to
include semantic diagnostics. Both workspace entry points check cancellation
before resolving the document or traversing dependencies.

`GetDocumentDiagnosticsWithAnalyzers` combines compiler diagnostics with
results from the document analyzer driver. Tree actions receive each owned
projection of a mixed macro file. Compilation actions run once per document,
on the consumer projection when present. Suppression and failure isolation
follow the driver. Queries without analyzer results reuse compiler diagnostics.

### Cached document analyzer queries

The internal analyzer-only queries accept either document and project IDs or
a document with an existing compilation. Both paths check cancellation before
a cache hit and before publishing results. They run tree actions on all owned
projections and leave compilation actions to the project coordinator. A failed
run can still return diagnostics from successful analyzers. The next request
retries the analysis.

The workspace keeps successful results in a weak table keyed by compilation
identity. Within a compilation, the document ID, project and document versions,
and suppression reporting mode distinguish entries. Build and analysis
compilations therefore have separate results. Late completion of work on an old
snapshot cannot replace results for the current compilation or root the old
compilation through the cache.

## Project diagnostic queries

`Workspace.GetDiagnostics` runs each enabled analyzer over the compilation.
A caller preparing to emit can supply its existing compilation. The internal
`GetProjectAnalyzerDiagnostics` path coordinates compilation actions and
reuses document analyzer results. It visits each owned projection of a source
document and processes generated trees without workspace documents separately.
Documents without a syntax tree, such as text notes, are skipped.

Both paths check cancellation before resolving project IDs, reading cached
results and publishing new results. Each compilation has its own weakly keyed
cache. Entries distinguish the project ID, version and query path. The direct
path caches only default requests. The coordinated path also distinguishes
whether suppressed diagnostics are included. Neither caches incomplete runs.
A busy-skip request reserves semantic access before analysis, returns an
unsuccessful result if access is unavailable and releases acquired leases in
reverse order. The caller can retry after access becomes available.

## Code fixes

The expression-to-block refactoring and the RAV9025 fix share one edit.
Selection stops at the nearest supported declaration, including a nested
function inside a method. The providers keep the original expression text,
indentation and LF or CRLF convention. They consume a terminating semicolon
and decline edits that would discard a comment or directive. They request
a semantic model only after the syntax and selection checks pass.

`GetCodeFixes` can analyze a project or accept an existing diagnostic snapshot.
The latter avoids running analyzers again. Providers registered for the diagnostic
ID and for `*` receive one callback per diagnostic. Each callback sees the full
diagnostic set. A canceled request stops even when the supplied set is empty.

Discovery and Fix All resolve an authored syntax tree by identity first. A
request builds its tree index as it scans documents. It normalizes file paths
only for the fallback lookup, so an exact tree match wins even if documents
share a path. Fix All groups diagnostics per document before freezing the
snapshot for the provider. See [provider scopes and equivalence keys](extending-projects.md#pair-diagnostics-with-code-fixes).

`ApplyCodeFixes` chooses the first eligible action in location and title order.
It publishes each changed solution before the next analysis. The workspace
therefore includes the final accepted change even when the iteration limit
is reached. Cancellation does not roll back previously published edits.

## Generated project inputs

The .NET project system writes a prelude when imports or aliases are present.
It keeps the first occurrence of each wildcard import in declaration order.
Namespace and static imports both use `.*`. Aliases follow the global block.

Before generating a target framework attribute, the project system checks
the workspace syntax trees for an existing assembly attribute. This respects
the project's parse options and custom syntax-tree providers. A document
without a syntax tree cannot contribute an assembly attribute. Invalid
framework names and projects with explicit metadata import settings skip
generation. Each generated document has the same source as its on-disk file.

## MSBuild evaluation on the .NET host

The evaluator resolves the requested configuration and target framework before
reading project items. When either is missing, it first reads the project's
defaults. Each pass owns its MSBuild project collection and disposes it after
copying the data the compiler needs. The resulting snapshot includes source
documents, resource names and visibility, analyzer and generator paths, target
contracts, evaluation inputs and output paths. The default target remains .NET.

A relative `TargetPath` belongs to the project that declares it. This applies
both to `MsBuildProjectOutputResolver` and to resolving the output of a
referenced managed project. Paths are normalized against that project's
directory even when the host runs from a different directory.

MSBuild registration selects the installed SDK. On a .NET host, the project
system uses Roslyn syntax to recognize C# compiler-plugin attributes. A comment
that mentions the attribute does not mark the project as a plugin.

### Evaluation cache lifetime

Each MSBuild project service owns a cache keyed by absolute project path,
requested target framework and configuration. Framework and configuration
keys ignore case and surrounding whitespace. Concurrent readers share a
successful evaluation. A failed evaluation leaves no entry, so the next
request can retry after a repair. Opening a project clears the service's
cache when the graph load finishes, including on failure. A compiler plugin's
project service can start with an evaluation from its caller.

On a hit, the cache checks the contents of the previously recorded files,
including imports, project files, sources and embedded resources. Comparing
SHA-256 bytes directly preserves detection of same-length edits with unchanged
timestamps and avoids allocating hexadecimal strings. This check still reads
the files. It cannot discover new files matched by a glob until reevaluation.

### Loading a workspace project

The project service supplies the workspace loader with framework resolution
and compiler plugin build callbacks. Each open operation starts from the
current solution. It indexes existing projects by absolute path and tracks
active and completed source projects separately. A reference to an active
source project reports a cycle. A completed project can be reused by both
arms of a diamond. Previously open projects still undergo plugin classification
when referenced by another project.

The loader reuses the project evaluation that classified a source dependency.
A reference query followed by opening a two-project graph now makes three
evaluation requests, with one cache hit and two evaluations. The service
cache is cleared on both success and failure. Each project receives its
ordered metadata references in a single solution update. The workspace
publishes the new solution only after loading succeeds. Generated files and
plugin builds can still leave files on disk if a later step fails.

Metadata mode requires a built assembly for a referenced project. An explicit
metadata provider supplies the target's references and options. Host compiler
plugins can still run, but their host assemblies do not become target metadata
references in that mode.

### Building compiler plugins

Compiler plugins execute on the .NET host even when the consuming project
targets neoCLR. The loader passes the plugin evaluation to the builder.
For Raven plugins the builder uses the evaluated output path when the
framework matches. It checks for a missing or empty DLL and a newer project
file before enumerating source files and dependency inputs. A current DLL
requires no plugin workspace. This timestamp check cannot detect a change
that preserves timestamps or a deleted source.

When rebuilding, the host opens the plugin project in a separate workspace.
The builder removes unused or unloadable macro references and their matching
metadata from a compilation snapshot. The original project stays unchanged.
Each build emits to unique temporary files in the output directory. Failed
emission leaves the old outputs in place. The PDB and DLL are replaced
individually after successful emission. The pair is not an atomic update.

Managed plugins use a nested `dotnet build` with the evaluated configuration
and framework. The child process clears inherited MSBuild path overrides,
as for package restore. Build errors include the project path and captured
compiler output.

### Saving workspace projects

The .NET host resolves the project filename before writing files. Relative
document paths resolve against that directory. With default compile items
disabled, the writer uses the same paths for source files and XML includes.
It skips generated prelude and target framework attribute files under `obj`.
An existing item keeps its XML namespace and metadata, including `Link` and
`PrivateAssets`. A single wildcard include such as `src/**/*.rvn` covers
matching documents unless an `Exclude` pattern applies. An excluded source
explicitly present in the workspace gets a separate include.

Saving updates the last unconditional declaration of a managed property
and leaves conditional groups alone. The writer edits the project XML
directly. It does not evaluate conditions, expand property expressions or
reconcile imported item rules. Review projects using those constructs
after changing source membership.

The project system preserves references when dependencies were opened as
metadata, including when an explicit metadata format matches the configured
provider. Such dependencies need not appear as source projects in the
workspace. The default target remains .NET.

### Explicit metadata project graphs

The MSBuild service delegates build ordering, reference collection and
watch input discovery to `MsBuildMetadataProjectGraph`. Build order is
dependency-first. A shared dependency appears once, and the root is last.
A missing project reports its path before MSBuild evaluates it. Projects
must agree on the metadata format and target platform. Dependencies must
produce libraries. Package and framework references require a different
loading path. Compiler plugins run on the host and stay outside this order.

Each traversal reuses evaluations by project path, framework and configuration.
Plugin classification uses the parent's effective settings. Each dependency's
own metadata evaluation uses the service's requested settings. When these
differ, the two evaluations are intentionally distinct. A later request
checks the evaluation cache again so edits are visible.

Build ordering reads no output assemblies. Reference collection validates
dependency artifacts through the provider before loading. Watch discovery
uses the same graph without requiring outputs to exist. It includes metadata
references, dependency outputs, XML and Raven documentation sidecars, project
and imported build files, provider inputs and host plugin inputs. The provider
receives each explicit project's absolute path once per watch request.

### NuGet assets on the .NET host

When the workspace requests a target framework without a runtime identifier,
it prefers the portable target in `project.assets.json` regardless of JSON
property order. Matching accepts both short and canonical framework names.
If only runtime-specific targets match, the first matching entry is used.
The same rule applies to framework packs and direct package dependencies.

Compile DLLs become metadata references. Runtime DLLs marked as compiler
plugins become macro references, with their runtime dependencies available
to the plugin loader. A runtime dependency alone does not grant the consuming
project a compile reference. Analyzer DLLs under `analyzers/dotnet/` are
selected from direct packages.

### Global package cache and restore on the .NET host

The loader first tries `obj/project.assets.json` if it is at least as new
as the project file. Without fresh assets or framework references it can
resolve complete packages directly from `NUGET_PACKAGES` or the user's
`.nuget/packages` directory. This shortcut requires a specific version or
an included lower bound. For example, `[1.0.0, 2.0.0)` can use a cached
1.0.0, while `(1.0.0, 2.0.0]` and `(, 1.0.0)` require NuGet selection.

Direct resolution prefers `ref/<tfm>` for compilation and scans `lib/<tfm>`
once for fallback compile references and plugin implementations. The loader
checks assembly dependencies when it finds a plugin. Missing plugin
dependencies, unreadable manifests and declared package dependencies require
restore. When restore is disabled, an incomplete result yields no references.

Restore writes an SDK project under `.raven/nuget-restore` in the project
directory. The child process keeps the selected package cache and clears
inherited MSBuild paths so the SDK can locate its own tools. The loader
reads both output streams concurrently and attempts to remove the temporary
directory on success or failure.

### Resolving the SDK core reference at design time

An SDK project can set `RavenUseHostFrameworkReferences=false` and still
declare `Microsoft.NETCore.App` through the SDK. At build time MSBuild
passes the selected pack through `ReferencePath`. The workspace evaluates
the project without executing `ResolveReferences`, so it records the core
framework item separately from package restore inputs. It looks up the
installed `Microsoft.NETCore.App.Ref` pack for the project's base TFM.
For example, a .NET 11 language server editing a `net10.0` project uses the
`ref/net10.0` assemblies to resolve `string`, `object` and `EventHandler`.

This lookup requires an evaluated core framework item and a matching
installed pack. It leaves explicit metadata cores, command-line overrides,
Windows Desktop pack selection and native neoCLR projects on their own
resolution paths. A missing pack cannot be replaced by the server's own
runtime assembly.

### NuGet framework references on the .NET host

The project loader reads reference pack requests from the selected framework
in `project.assets.json`. Explicit framework references also work when the
SDK omits download dependencies. The compiler resolves Microsoft.NETCore.App
separately. For other frameworks the loader checks configured .NET roots,
the user's `.dotnet` directory and platform defaults in that order. Within a
root it prefers shared runtime assemblies when a version is known, then
the pack's `ref/<target framework>` assemblies.

Version selection tries an exact directory, then the highest installed
version with the requested major and minor, then the highest installed
version. An unspecified version uses the last fallback. The fallback scans
directories once, ignoring unparseable names and comparing numeric versions
without prerelease suffixes. This preserves the loader's existing fallback
across major versions, which does not guarantee API compatibility.
