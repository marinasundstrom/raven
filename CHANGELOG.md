# Raven Changelog

Behavior-focused timeline covering **2025-09-12** to **2026-12-30**.

## Unreleased

- Let neoCLR test builds reuse validated outputs before opening the compiler workspace for eligible projects. Honor the application manifest when building its separate test library. Unknown generators still run live. [Test build behavior](docs/compiler/project-system.md#checking-a-test-build-before-opening-the-workspace)

- Identify the neoCLR project output as a managed assembly in the terminal. Preserve the output-path prefix consumed by earlier SDKs.

- The neoCLR project driver runs live source generators and reuses an existing assembly when their output and other build inputs match. Generator diagnostics still reach the caller on repeated builds.

- The neoCLR project driver can reuse verified build outputs for TOML and XML projects. Source additions, edits and removals, changed dependencies and missing outputs trigger rebuilding. [Project build behavior](docs/compiler/project-system.md#incremental-neoclr-project-builds)

[Release preview and compiler benchmark comparisons](docs/release-notes/unreleased.md)

- Both compiler workspaces open TOML project manifests and expose declared package versions. TOML projects can select linked sources, local project and compiler-plugin references, and compiled assemblies. TOML and MSBuild projects share native SDK and package resolution for neoCLR. [Project format and SDK selection](docs/compiler/project-system.md#opening-a-toml-project)

- The language server discovers and watches `raven.toml` in VS Code. TOML-only projects use the shared project evaluator for cross-file navigation and configuration reloads.

- Packaged language servers can supply an SDK companion project when an opened file falls outside its declaring project. Native editor projects can consume source compilations targeting neoCLR with native metadata and a matching core identity. Added coverage for references from a different target, metadata mode or core assembly. Authored projects take precedence.

- Hovering a function parameter now shows the name of its function instead of the enclosing module or namespace.

- The neoCLR-enabled language server now uses the SDK selected by `neo sdk use` when VS Code starts without `NeoClrBundleRoot`. Linked files and package types resolve in both TOML and MSBuild projects.

### Compiler

- Fixed constructor shorthand such as `[.("Ada")]` in a collection literal targeting `ImmutableList<Person>`. The compiler uses the builder's element type to resolve the constructor.

- Invocation-only analyzer traversal skips semantic queries on imports and type annotations. Mixed operation registrations retain their existing coverage.

- Repeated type lookups reuse reflection misses within each metadata module. Dynamic assemblies still support types added after a lookup.

- Repeated semantic queries now reuse a per-model index of local type declarations, reducing full-file scans during unused-import analysis.

- Made the compiler-generated fallback for closed-hierarchy metadata internal. C# projects can reference Raven.Core and Raven.CodeAnalysis together and use the public `ClosedHierarchyAttribute` without ambiguity.

- Native neoCLR application project builds now stage private project and DLL references and emit a portable dependency manifest. Shared SDK assemblies remain in the framework. See [native project outputs](docs/compiler/neoclr-cli-bridge.md#relocatable-native-application-output-development).

- Fixed .NET metadata import and completion for ordinary methods named with `get_`, `set_`, `add_`, `remove_` or `op_` prefixes. For example, an imported `get_Value(int)` can now be called alongside the `Value` property.

- Preserve the typed result of a match arm that calls a method returning `Never`. Native verification now accepts the result join for methods such as HumanizedInstant.ToString. Shared lowering tests cover a wrapped call, an explicit transfer and the legacy Unit-returning fault intrinsic.

- Fixed native dispatch of static and instance interface property getters on constrained type parameters. Explicit generic calls can infer associated unit types from the receiver’s interface conformance, including calls with no value arguments.

- Both compilers skip name index construction for imported namespaces with one registered member and preallocate larger indexes.

- Named lookups in imported namespaces now search only matching members, preserving registration order and current declaration visibility.

- Both compilers reuse qualified metadata names on repeated namespace misses while checking for newly registered types.

- Both compilers avoid building redundant candidate collections for metadata names with multiple generic arities, such as `System.Action`.

- On .NET, matching an unconstrained `T?` against `T` now rejects null even when the inferred type argument is nullable. Exact generic union payload captures still preserve a present null.

- The Raven-written compiler now infers associated types from explicitly supplied receiver types on neoCLR and emits constrained interface getter calls like the C# implementation.

### Compiler driver

- MSBuild avoids recompiling projects that embed core types when only the unused Raven.Core path changes. Changes to `RavenBuildArgs` now trigger recompilation.

- The Raven compiler project uses `--no-compiler-references` to exclude implicit compiler and standard macro references. This keeps its emitted types independent of the C# compiler used to build it.

- The neoCLR project runner forwards application arguments after `--` to the selected host, preserving empty and option-like arguments.

### Documentation

- RavenDoc recognizes native extension declarations whose operators carry the declared receiver in parameter metadata.

- RavenDoc now uses the same constructor and operator names in lists and page headings. Type declarations show names such as `Object` and `Decimal`. Operators such as `==` and `!=` have separate pages. Links to hidden namespace containers open the namespace page. Imported C# extension groups show their declaring class and receiver.

- RavenDoc now links getter, setter and event accessor IDs to their property, indexer or event pages. The website checks every cross-reference path, including entries that no article links to.

- RavenDoc keeps **Browse** and **On this page** within reach as readers scroll on small screens. Browse opens the documentation or API tree. On this page jumps between headings and highlights the current section.

- RavenDoc highlights labeled XML, Bash, JavaScript, JSON, C#, C, Rust, SQL, HTTP, TOML, INI, Markdown, PowerShell and neoIL examples. Shell examples also highlight common commands such as `rvn` and `dotnet`. Unlabeled samples stay plain.

- RavenDoc highlights one topic at a time when several sidebar links point to headings on the same page. The highlight follows links and scrolling.

- RavenDoc now gives inline code a subtle background and rounded border in both themes. Code samples use the same background. Linked identifiers are underlined, and long identifiers retain their outline when they wrap.

### Breaking changes

- None recorded.

### Fixes

- Go to Definition on a type argument in a generic member call opens the type declaration. Selecting the method name still opens the method.

- Fixed invalid .NET code when an array combines a leading local value with
  a comprehension that disposes its enumerator.

### Website

- The Playground accepts input in Output when programs call `Console.ReadLine()`
  or `Console.Read()`. Try booking seats or choosing a server port. Input
  requires HTTPS or localhost and service workers.

- Fixed a false `RAV1016` on `catch (Exception error)` in the browser
  playground by using only targeting-pack assemblies for .NET framework types.

## 0.1.18 - 2026-12-30

[Release notes](docs/release-notes/0.1.18.md)

### Breaking changes

- None.

### Fixes

- Skip native framework DLLs during .NET emission so Windows web projects
  can resolve the managed ASP.NET Core assemblies.
- The .NET compiler driver now records the final portable PDB filename in the
  assembly, so debuggers and symbol services can match it after publication.

## 0.1.17 - 2026-12-30

[Release notes and upgrade guide](docs/release-notes/0.1.17.md)

Raven can rebuild its compiler library in Raven on .NET 11. The distributed
SDK and language server continue to use the stabilized C# compiler. Both
implementations remain in the repository and share regression tests.

### Breaking changes

- **Collections.** Replace `![...]` with `[...]`. Untargeted .NET literals
  infer mutable `List<T>` or `Dictionary<K, V>`. Specify an immutable target
  when required. The syntax API drops `ExclamationToken`,
  `IsMutableByDefault` and `IsImmutableByDefault` on collection expressions.
- **Records.** Generated display text uses public readable members and
  unquoted strings. Equality includes stored private state. Empty records
  lose the zero-argument `Deconstruct`. Change `other:` to `original:` in
  named calls to synthesized record-class copy constructors.
- **Macros.** Rename `timer!` to `stopwatch!` and `TIMER002` to `STOPWATCH002`.
- **Compiler API.** Symbol and operation interfaces drop their `I` prefix.
  For example, use `TypeSymbol` and `ArgumentOperation`. Concrete operation
  classes use the `Implementation` suffix. Rebuild compiler clients.
  Check for missing operands on rethrows and review identity comparisons
  for macro and documentation models that now use value equality.

### Highlights

- **Language.** Added `T[](count)` array allocation, constructor delegation
  through `: self(...)`, stored properties and additional constructors in
  records, the uninhabited type `!`, and bare rethrow in catch bodies.
- **.NET code generation.** Preserved present null values in unconstrained
  generic captures and fixed cancellation token reads in async iterator loops.
- **Editor.** Fixed missing .NET framework types and event parameter hover
  in SDK projects. Preserved inlay hints during partial refreshes and added
  optional propagation hints and metadata polling.
- **Incremental diagnostics.** Reuse validated .NET metadata and avoid
  repeated host assembly scans. [Benchmarks](docs/compiler/api/performance.md#avoiding-redundant-host-assembly-enumeration-on-net)
  cover trivia and method-body edits in both compilers.
- **Targets.** .NET remains the default. The shared compiler integrates
  experimental [neoCLR support](docs/compiler/target-platforms.md) with
  separate runtime contracts, metadata and emission.
- **Bootstrap.** The [retrospective](docs/compiler/architecture/bootstrap-retrospective.md)
  records the self-build, shared tests and stabilization work.

### Detailed changes

The following development log includes intermediate designs and validation
results. The release notes above describe the final behavior.

- Fixed hover on inferred lambda parameters in event subscriptions and
  removals before diagnostics have bound the enclosing method.

- Fixed false editor diagnostics for `string`, `object` and event handlers in
  SDK projects that disable host framework references but still reference
  `Microsoft.NETCore.App`.

- Both compilers skip enumerating loaded .NET assemblies when runtime
  registration already has a cached assembly or a known path.

- Both compilers reuse resolved .NET assembly references across compatible
  edits and defer module lookup tables until first use.

- Both compilers reuse the discovered .NET core identity and loaded reference
  names across compatible edits. Core discovery retries previously inaccessible
  candidates in their original order.

- Both compilers skip repeated plugin marker reads for ordinary .NET
  references when edits reuse a validated metadata session.

- The language server keeps unaffected inlay hints and their insertion
  positions visible across partial refreshes while edits are pending.

- Both .NET host implementations reuse loaded assembly names during
  incremental diagnostics, reducing allocations even for whitespace edits.

- Both parsers now report `RAV1000` for a missing right operand before a
  closing brace or end of file. Restoring the operand clears the error.

- Compatible .NET compilation snapshots reuse successfully loaded reference
  images. New snapshots still validate inputs and own their symbols.

- Both compiler implementations now allocate macro expansion caches on first
  use. Diagnostic queries on ordinary files skip empty macro dependency scans.

- Fixed unstable native core output across project loads. Both compiler
  implementations preserve project document order and synthesize a record's
  copy constructor even when the source core is still declaring Object equality
  members.

- RavenDoc highlights the current section in “On this page” as you read. Long
  outlines scroll independently and keep the active link in view. API pages
  show the indicator at the same viewport widths as articles.

- Windows Forms and WPF project loading now preserves `EnableWindowsTargeting`
  during workspace restore and reads desktop targeting packs from NuGet.
  This restores metadata lookup and hover on non-Windows development hosts.

- SDK builds that pass explicit references and a base framework now retain
  the matching platform target when looking up restored NuGet assets.

- Fixed first-build errors after compiler generators rename or delete
  source files in an existing checkout.

- Fixed automatic .NET `Raven.Core.dll` discovery in the repository MSBuild
  targets so native neoCLR projects no longer import a CLI assembly from
  the checkout. Default .NET and CLI bridge projects keep core discovery.

- Fixed loading of in-memory Blazor macros when the .NET compiler has
  isolated ASP.NET Core dependencies for projects targeting different
  framework versions. Macro discovery can reuse the matching loaded
  framework assembly without adding target references.

- Restored the ten callable `SymbolExtensions` getters in the Raven
  compiler library. C# consumers can use the same named arguments for
  static calls as they do with the C# compiler library.

- Fixed .NET emission of minimal APIs after opening projects that use
  different ASP.NET Core versions in the same compiler process. A prior
  metadata lookup could leave `WebApplication` without its matching
  runtime dependencies.

- **Breaking change** for named calls to synthesized record-class copy
  constructors. The parameter is now `original`, matching C#. When recompiling
  against a rebuilt library, change `other:` to `original:` or pass the
  argument positionally. Explicit constructor parameters and record structs
  keep their existing names.

- Restored C# receiver parameter names on nine Raven compiler extension
  methods for text, tokens, documentation IDs and workspaces. Static calls
  that used the Raven port's generated `self` parameter must use the
  corresponding C# name or pass the receiver positionally.

- Restored C# extension-call syntax for `TypeSymbol.ResolveMembers(name)`
  when referencing the Raven-written compiler library.

- Implicit parameterless constructors on abstract classes are now protected
  in both compilers. Explicit constructor accessibility is unchanged.

- Removed an unintended parameterless constructor from the Raven-written
  `SemanticModel`. Construction requires a compilation and a syntax tree,
  as in the C# compiler library.

- Restored the C# compiler library's inheritance metadata in the Raven port.
  .NET consumers can derive from `CompletionService` and `SyntaxReference`.
  `SourceText`, `TextLine` and `TextLineCollection` retain their existing
  constructor restrictions.

- Fixed a .NET host issue where a library loaded for a previous compilation
  could supply the wrong namespace marker and hide functions from consumers.

- Restored C# named arguments for `TypedConstant.Deconstruct` and
  `MacroParameterBinding.Deconstruct` in the Raven-written compiler library.

- Fixed duplicate `Deconstruct` diagnostics when a positional record, class
  or struct declares its own matching method. Overloads with different
  output types no longer suppress the positional method. Matching methods
  in a different part of a partial type work in either file order.

- Fixed duplicate .NET closure type names when overloaded methods capture
  variables in lambdas at the same position in each method's lambda sequence.

- Fixed an assembly emission crash for generic extension properties and
  indexers on .NET. Their metadata now uses the declaring type's generic
  parameters for index keys and return values.

- Removed a per-call allocation when the Raven-written compiler checks
  cached friend assembly access on .NET. Both grants and denials now reuse
  the cached decision without allocating a lookup callback.

- Fixed duplicate macro contract references when building the standard macros
  for the Raven-written compiler on .NET. Mixing the host and target contracts
  could break generic constraint checks or produce an unloadable plugin.

- The Raven-written bound tree walker now visits nested pattern operands in
  source order and treats variable expressions as leaves, matching C#.

- Fixed unqualified reads of sibling instance properties inside extensions.
  A missing receiver in a static member now produces a diagnostic during binding.

- Fixed C# discovery of Raven instance extension properties on .NET. Raven
  emits `ExtensionMarkerAttribute` and still reads older Raven markers.

- Generated Raven syntax factories now match C# when a list slot is optional.
  The full `SyntaxFactory.TypeParameter` overload takes a non-nullable
  `SeparatedSyntaxList<TypeParameterConstraintSyntax>` value.

- Built-in analyzer registration now enumerates existing analyzer references
  at most once per call, preserving the configured order and exclusions.

- Fixed `T()` on .NET when `T` has a `new()` or `struct` constraint.
  The call invokes the actual parameterless constructor. The neoCLR
  bridge reports RAVT009 until it supports generic construction.

- Fixed completion inside partially typed `self` and `goto` names. Label
  suggestions include forward labels outside an inner block, preserve
  keyword escapes and exclude labels in nested functions.

- Fixed property-pattern completion for nested members, inaccessible
  getters, and edits inside a member name. Target-typed enum completion
  now resolves property annotations from their declaring files.

- Fixed qualified alias completion filtering out valid suggestions when
  editing inside an identifier. Matching stops at the caret and accepting
  the suggestion replaces the entire identifier.

- Fixed completion treating explicitly generic import names as namespaces
  or types with a different number of type parameters. Ordinary member
  completion now respects a value that shadows a type, and type parameter
  lookup checks enclosing declarations when a method has no matching name.

- Fixed member completion suggesting members of a local after its
  declaring block had ended.

- Conditional member completion now suppresses suggestions for calls
  returning `unit` or `void` even when the method symbol is unavailable.

- Member and pipe completion now hide members of a `fileprivate` extension
  outside its declaring file, even when the member itself is public.

- Fixed type inference in `if` and `if let` expressions when one branch
  exits early. A `return` or `throw` no longer forces an unrelated conversion
  on the value produced by the other branch.

- Pipe completion filters stage names up to the caret and preserves existing
  argument lists. Property suggestions respect setter nullability and are
  limited to stages without a call argument list.

- Completion after an initializer or assignment operator now offers visible
  values and preserves the operator. Fixed array lengths no longer replace
  the suggestion list with a single number. Local functions in the implicit
  entry point now appear alongside other visible values.

- Attribute argument completion now offers enum members after a leading dot
  when overloads include a single enum type alongside non-enum alternatives.

- Attribute completion now filters up to the caret when editing an existing
  name and replaces the whole identifier, preserving any namespace qualifier.

- Member completion now uses the semantic model's constructor and lambda
  types. Conditional access completion checks the available type arguments
  before selecting an `Optional` or `Result` payload.

- Async completion now uses the same keyword fallback as synchronous
  completion when the semantic model is unavailable. Fallback respects the
  caret and avoids replacing previous identifiers or editing comments and
  literal text.

- Macro completion preserves the colon when editing a named argument and
  excludes names used by other arguments. Freestanding macro names are now
  offered in type-member and namespace declaration syntax.

- Qualified import completion now filters on the prefix before the caret
  and replaces the whole identifier. The fast path accepts tabs after
  `import`, and the wildcard no longer hides a type named `__import_wildcard`.

- Import completion now inserts `char` without an unnecessary `@` when
  the importing file disables the `char` keyword.

- The RAV9012 guard rewrite now uses `.Some(...)` so it works without
  importing the union cases. It preserves escaped identifiers and skips
  unsafe renames, writes to the captured local and commented guards.
  Both nullable actions ignore stale document snapshots.

- Match fixes now add missing arms inside inline and nested matches,
  preserve local indentation and line endings, and keep comments and
  closing braces when removing a redundant catch-all.

- .NET runtime compilation and scripting now tolerate a temporary host
  assembly disappearing after discovery but before metadata loading.
  Explicitly requested references still report missing files at load time.

- Implementing missing interface members now preserves static properties
  and local line endings, emits identical stubs only once and avoids a
  spare blank line before an inline closing brace.

- Fixed false RAV1023 diagnostics between declarations separated by
  carriage returns. Parsing adjacent line separators now preserves the
  original text even when the lexer gives them the same token kind.

- Suppressing a warning now adds its ID to an existing preceding
  `#pragma warning disable-next-line` or equivalent line comment.
  Earlier warning IDs continue to apply to the same code.

- Removing imports preserves trailing comments, other imports on the
  same line, and enclosing namespace braces. Bulk removal now includes
  imports in nested namespaces.

- Fixed a .NET compiler crash when applying `!` to an annotated generic
  result stored directly as a value type, such as `SortedSet<int>.Min`.

- The explicit cast fix now groups compound expressions so the conversion
  applies to the whole value. Removing a redundant cast retains comments
  before its operand.

- Adding an inferred return type to a nested function now annotates the
  function identified by the diagnostic and leaves its enclosing method alone.

- Removing an unused property preserves comments and line endings around
  the declaration, including when it is the only member of a type.

- The static member fix now separates `static` from explicit access
  modifiers. The private member fix handles `private protected` and skips
  edits that would discard a comment between modifiers.

- The LINQ code fix for `RAV9014` now reuses a trailing argument comma
  when inserting an error factory and keeps the original method name
  outside the edit.

- String concatenation fixes and refactorings preserve named string
  constants, numeric addition, braces and escaped dollar signs. They skip
  edits that would discard comments or directives.

- Union-case code fixes skip missing or stale rewrite data, preventing a
  diagnostic type name from replacing a declaration.

- The block-body code fix and refactoring select the closest declaration
  and preserve CRLF line endings. Both skip edits that would remove comments
  or directives around the expression.

- Method groups assigned to nullable delegate targets now use the declared
  delegate type, including event subscriptions and removals. Declaring types
  can read their field-like events without an emission failure. Invalid event
  reads report `RAV0201`.

- Converting an ad hoc workspace to a Raven workspace now preserves the
  project graph, target frameworks, and project and document identities.
  Saving a document accepts a bare filename. Watching a project with a
  relative path resolves its directory before subscribing to file changes.

- Workspace builds of Raven compiler plugins now use separate temporary
  outputs for each build. Failed emission leaves the previous DLL and PDB
  in place. Nested managed plugin builds resolve MSBuild from the selected
  .NET SDK without inheriting the host's MSBuild paths.

- Saving an MSBuild workspace project now accepts bare filenames, keeps
  metadata on existing source and plugin items, and avoids adding duplicate
  plugin references or sources already included by a simple wildcard.
  Conditional property groups and explicit metadata dependencies survive saves.

- Opening a workspace project now rejects cyclic source references before
  publishing the solution. Relative and absolute paths to the same project
  reuse one workspace project. Source dependencies reuse the evaluation
  obtained during reference classification.

- Explicit metadata project graphs now report a missing referenced project
  with its path in `FileNotFoundException.FileName`. Metadata watch discovery
  reuses project evaluations within a request and asks the provider for each
  project's inputs once.

- The .NET project loader no longer selects an excluded lower bound or
  mistakes an upper bound for a minimum version in the NuGet global cache.
  These ranges use NuGet restore when allowed. Nested restore now escapes
  project XML values and drains both output streams concurrently.

- When a NuGet assets file lists a runtime-specific target before a matching
  portable target, the .NET project loader now uses the portable entry for
  framework-only requests. This prevents missing compile references.

- NuGet framework references now search the user's `~/.dotnet` installation
  after the configured .NET roots. When the target supplies no version,
  the project loader selects the latest installed pack and skips malformed
  version directories.

- The .NET project loader resolves a referenced project's relative
  `TargetPath` from that project's directory, including when the compiler
  runs from a different working directory.

- The .NET project loader retries failed extension loads on later requests.
  Framework attribute generation now checks the workspace's syntax trees,
  including files recognized by a custom provider.

- `Workspace.ApplyCodeFixes` now publishes the last accepted edit when the
  iteration limit is reached. Canceled code-fix discovery also stops for
  empty diagnostic sets.

- Workspace project diagnostics now honor cancellation on cache hits. Project
  analyzer queries skip non-source documents instead of failing when a file
  has no syntax tree.

- Canceled workspace document analyzer requests now stop even when the
  workspace already has a cached result.

- Analyzer queries for mixed local macro documents visit both owned projections
  and invoke compilation actions once per document.

- Workspace syntax diagnostics now use the authored document, including
  local macro files, without compiling the project. Canceled document
  diagnostic requests stop before resolving project references.

- Detached document semantic queries now respect assembly names, project
  options and references. Removed documents return no model or expanded root.
  Pre-canceled queries stop before compilation.

- The null-comparison code fix skips edits that would discard a comment or
  directive. Comments inside the retained operand stay in place.

- Expression-body conversion now finds the nearest local function when the
  selection is inside a method.

- Converting a conditional to a match now selects the nearest nested conditional
  and preserves CRLF line endings. Canceled requests stop before invoking providers.

- Fix All now honors cancellation during change collection and before applying
  the final batch, including cancellation from the last action.

- Failed workspace rebuilds now preserve the last successful document versions
  in both compilation caches. Adding the same project reference twice is a no-op.

- Concurrent workspace readers now share one project or document object per
  ID within a solution snapshot. Edits reuse the immutable project index.

- Bootstrap ownership manifests with missing or null disposal interface names
  now report invalid manifest data instead of a dictionary argument error.

- Document analysis now respects `ConcurrentAnalysis = false` and propagates
  cancellation even when no analyzers are registered.

- Fixed `ProjectInfo` updates dropping the default namespace and rebuilding
  unchanged parse options. `ProjectReference` now uses value equality by
  project ID, including in sets and dictionary keys.

- Aligned workspace implicit source checks with the SDK rules for legacy
  extensions and hidden directories. Configuration names that normalize
  to `.` or `..` now fall back to the default configuration.

- Fixed generator discovery when an assembly can load only some types.
  Analyzer and generator references skip open generic types during discovery
  and reject null inputs and unusable explicit types at construction.

- Fixed concurrent syntax tree creation returning different trees for the
  same document snapshot. Unchanged names and paths now retain the existing
  `DocumentInfo` and its cached tree.

- Fixed `VersionStamp` ordering and equality when timestamps or global tags
  exceeded the old packed ranges. Creating stamps concurrently now reserves
  distinct ticks. The numeric display can exceed 64 bits.

- Fixed unsafe `RAV9004` suggestions when another variable in the same
  declaration is reassigned or captured. Nested functions and lambdas now
  check their own locals once. The check also covers constructors and operators.

- Fixed a duplicate `RAV9021` on `+=` expressions with string concatenation
  on the right. The suggestion highlights the concatenation once.

- Fixed member suggestions for generic overloads and constructed types.
  `RAV9016` now counts calls through delegate fields. `RAV9017` recognizes
  inherited instance access and distinguishes calls on another receiver.

- Fixed `RAV9011` suggesting target-typed union case syntax for static
  factory methods and missing members.

- Fixed `RAV9031` for namespace imports used by extension calls and for
  unused imports of namespaces defined in other source files.

- Fixed unused local and parameter diagnostics for indexed writes and
  compound assignments. Lambda locals are now reported once, and reading
  a shadowing declaration leaves the outer declaration eligible for a warning.

- Fixed false `RAV9037` warnings on extraction methods belonging to nested
  types such as `System.Box.Optional<T>` and `System.Box.Result<T, E>`.

- Fixed `RAV9020` and the redundant accessor refactoring so removing a
  property or indexer accessor list no longer discards comments inside it.

- Fixed unused-member diagnostics for references through constructed generic
  types. A generic method overload with a different number of type parameters
  from an interface member is now checked independently.

- Fixed a false `RAV9033` warning when a function implicitly returns a
  disposable local, including a parenthesized local.

- Fixed spurious .NET nested type ambiguities after importing extensions
  on constructed generic types such as `ImmutableArray<int>.Builder`.

- Fixed .NET emission for constructed generic members with by-reference
  parameters, including `ReadOnlySpan<int>(in value)` and `Span<int>(ref value)`.

- Reduced .NET emission work when no PDB is requested by skipping debugger
  source lookups and document checksums.

- Fixed a parser bug that could discard a standalone block after a call.
  An object initializer must open on the same line as the argument list.

- Fixed false errors in document diagnostics for inherited interface
  properties, methods and conversions across source files.

- Fixed union payload selection when case names differ only by underscores.
  Exact field names now take precedence over legacy spellings.

- Fixed skipped user-defined conversions between nullable references in
  arguments and returns. These conversions now report `IsLifted == false`.

- Fixed .NET verification failures when constructor deconstruction assigns
  readonly fields through implicit or explicit `self`.

- Fixed invalid .NET IL when a lambda captures a struct receiver and reads
  its fields after the enclosing call returns.

- Fixed invalid .NET IL when returning `null!` or a null-valued conditional
  block as a reference-constrained generic result.

- Fixed invalid .NET IL for collection spreads in primary constructor base
  arguments and explicit `base(...)` and `self(...)` initializers.

- Fixed invalid .NET IL when assigning a constructed value with a nested
  collection spread to a field, property, indexer, array or by-reference parameter.

- Registering additional analyzer operation kinds no longer makes function
  declarations appear as expression statements.

- Reduced allocations when looking up source namespace members by name.

- Analyzer symbol actions registered for `SymbolKind.Field` now receive enum members.

- Reduced allocations during reflection metadata lookup by keeping assembly
  and type names separate in the module cache.

- Bound-tree views now show the narrowest source span and its binder when
  a failed expression also represents an enclosing call.

- Reduced repeated metadata searches for same-named types during namespace
  import lookup after source declaration.

- `PrintBoundTree` now prints `<no bound nodes>` for an empty view instead
  of silently returning.

- Fixed `TypeParameterSyntax.Constraints` throwing when constraints were
  omitted or removed with `WithConstraints(null)`. It now returns an empty list.

- `SyntaxFactory.TokenList` and `SyntaxTokenList.Add` now reject uninitialized
  tokens with `ArgumentException`. Parser recovery tokens remain valid.

- Fixed a .NET type loading failure for records and unions when a class
  shares the full name of the optional `IRavenStructuredDisplay` interface.

- Fixed a stack overflow when a neoCLR source-defined `System.Object` declares
  a class base. The compiler now reports `RAVT003` and rejects emission.

- Fixed RAV1503 for inferred neoCLR string maps when the runtime supplies
  a checked `HashMap` constructor. The inferred type is `Map<string, V>`.

- Fixed neoCLR emission and import of static extension operators with
  a matching receiver operand, including receivers on the right of a
  binary operator.

- Reused string overload candidates during fallback binding and removed
  recursion when looking up constants under nested conversions.

- Moved mixed-error `Result` chain selection into the neoCLR runtime
  contract. .NET keeps distinct errors nested. Native neoCLR chains
  require a unique most specific shared error interface.

- Fixed RAV1503 when an unannotated `if` expression chooses between an
  interface and a value type implicitly convertible to that interface.

- Fixed a compiler crash when a property pattern used a namespace as its
  type. Simple and qualified namespace names now produce RAV0103.

- Block binders now allocate the recursion guard for incomplete local
  declarations only when a lookup needs to retry binding.

- Reduced temporary allocations during block semantic queries. Query
  scopes now release the binder lock even if snapshot setup or restoration
  fails.

- Fixed a race where concurrent expression binding on the same block
  could use another caller's return permissions.

- 2026-12-29: Enum member attributes bind to their field declarations. Native emission preserves them on literal field definitions and imports System.Enum receivers across assemblies.

- Fixed `GetTypeInfo` returning the caller's target as the natural type
  of a typed macro expansion when queried before diagnostics.

- Fixed generic calls and static member access silently accepting missing
  or inaccessible qualified type arguments. Diagnostics now point to the
  failing part of the name.

- Fixed leading-dot members losing their expected type in variadic
  method and constructor calls, collection literals targeting enumerable
  interfaces, and grouped equality operands.

- Fixed grouped operands such as `(value) == other` being parsed as casts
  with missing operands.

- Fixed `try` expressions silently producing an error type when the runtime
  result union is missing or malformed. RAV1926 now identifies the missing
  contract. Symbol lookup no longer substitutes a local `Result` type.

- Fixed symbol queries on method references inside explicit delegate casts.
  They now report the selected overload or constructed generic method, or
  retain failure candidates when the signature is incompatible.

- Fixed native neoCLR emission rejecting `nameof` in method bodies with
  NEOMETA001. Portable lowering now emits the resolved string constant.

- Fixed `nameof` accepting incomplete member chains such as
  `nameof(Console.WriteLine.Missing)`. Constant queries now return the
  resolved name for valid operands.

- Fixed explicit casts ignoring the requested callable signature for
  method references. Invalid targets and unmatched overloads now report
  diagnostics. A reference test such as `null as string` now returns null.

- Fixed invalid .NET code for async functions returning `ValueTask<T>`
  without an `await`. Returning the payload directly could crash the caller,
  including when the payload was `unit`.

- Fixed synchronous local functions and lambdas inside async functions
  accepting `await` and `await for`. Both now report RAV2700 at the nested
  `await` keyword.

- Native neoCLR emission now identifies unsupported function-valued tuple
  elements by name with NEOMETA001 instead of a generic metadata failure.

- Fixed target-typed tuple elements rejecting in-range integer constants
  and accepting method references in non-callable slots.

- Fixed failed indexer reads overlooking accessible extension indexers.
  RAV0022 now lists their parameter signatures alongside instance indexers.

- Fixed unterminated character literals being bound as string constants
  during error recovery. The lexer diagnostic is preserved.

- Fixed empty XML and Markdown sidecars when documentation was the first
  request on a compilation.

- Compiler-supplied default and static constructors now report
  `IsImplicitlyDeclared` and no longer copy the type's documentation.

- Fixed overload diagnostics being hidden by errors at matching offsets in
  other syntax trees. Lambda argument checks now detect errors nested inside
  return expressions.

- Fixed the bound type of lambda bodies that discard an expression result
  for a completion-only callback. The body now yields `unit` while semantic
  queries on the expression retain its original type.

- Fixed source links for neoCLR module functions that share a name with
  local functions. Missing or malformed declaration maps now fall back to
  file-level lookup.

- The experimental neoCLR backend now emits explicitly static local
  functions with supported synchronous bodies and no captures.

- Fixed spurious RAV1501 and non-exhaustive match diagnostics when a
  qualified union case such as `Choice.Some` tests the active variant
  without unpacking its payload. Constructing the value still requires
  the payload.

- Fixed a false RAV0174 when a later initializer in a comma-separated
  declaration reads an earlier binding and an enclosing block declares
  the same name further down.

- 2026-12-28: Positional records on neoCLR can bind associated types declared by an interface. A mismatched associated argument now reports the receiver’s declared binding and the supplied type (RAV0481).

- 2026-12-28: The neoCLR native emitter supports computed getters and binary operators on positional record structs.

- 2026-12-28: RavenDoc resolves C# types, overloads and bodyless interface members in .NET assemblies to GitHub declaration lines using matching portable PDBs, Source Link and checksum-verified source.

- RavenDoc can link imported neoCLR types and individual overloads to their declaration lines using the compiler’s assembly-matched documentation sidecar.

- 2026-12-28: Added an active experiment list to the README and a documentation example for native integer range refinements, with direct links to the published experiment branch and sample.

- VS Code propagation inlay hints are opt-in and can be toggled independently of name and inferred-type hints.

- RAV0505 now checks the full metadata name of `System.ObsoleteAttribute`.
  Unrelated attributes named `Obsolete` or `ObsoleteAttribute` no longer
  trigger warnings or hide a later obsolete error.

- Extension methods, properties and events now report RAV0332 on
  `private`, `protected` or `fileprivate` instead of silently publishing
  the member as public.

- On .NET, getters for `unit` properties now return the property value.
  Matching a union case with a unit payload no longer throws
  `InvalidProgramException`. Ordinary unit methods still return `void`.

- A bare union case missing a required payload now reports RAV1501 during
  binding instead of failing during emission. A single unit payload can
  still be omitted. Leading-dot generic calls stop after an arity or
  constraint failure without reporting conversions against open parameters.

- Leading-dot method calls now infer omitted leading type arguments just
  like qualified calls. An explicit generic call no longer reports a
  constraint error from a rejected overload when another overload matches.

- Constructor calls with reordered named callbacks now keep an applicable
  non-generic overload when a generic type shares its name. Expanded
  `params` callbacks use the delegate element type during constructor inference.

- Rebinding a generic call with an invalid type argument now preserves the
  constraint diagnostic without adding a spurious missing-overload error.

- 2026-12-28: On .NET, `xml!` resolves scoped XML namespaces and preserves their declarations. `xml!` and `json!` preserve literal dollar signs in generated text, and both macros map splice binding diagnostics to the authored identifier, including XML attribute values and element content.

- Namespace calls now use the selected overload’s declaring type when
  methods come from multiple containers. An invalid argument preserves
  candidates from all contributing containers for semantic queries.

- Union case field initializers now use the same case-insensitive name
  matching as named arguments for target typing. For a field declared
  `Phase: Phase`, `phase = .Ready` no longer reports `RAV2010`.

- Reordered named arguments now use the matching parameter for target
  typing when the callable is already known. This fixes incorrect local
  types for named `out let` and `out var` declarations.

- `stackalloc` now reports `RAV1922` for negative named constants and
  constant expressions. A parenthesized name before `]` stays a grouped
  expression, including in allocation counts and index arguments.

- Collection literals now ignore inaccessible `Add` overloads when typing
  entries. Direct dictionary construction now checks access to the
  parameterless constructor. The .NET immutable dictionary factory still works.

- 2026-12-28: Renamed the standard `timer!` macro to `stopwatch!`, including its release diagnostic (`STOPWATCH002`). Update existing invocations.

- neoCLR string map literals now select public constructors and the typed
  `Add` overload by signature. Unrelated overloads no longer capture entries.

- Exhaustive matches can omit cases with a required Never payload on .NET and neoCLR. Native core contracts accept `Panic(string) -> !`, including calls in getter tails. Reachability tests cover imported terminal calls, eager arguments, conditional branches, match arms and short-circuit operands.

- RavenDoc lists extensions on the canonical Never type only when they declare it as their receiver.

- 2026-12-28: RavenDoc uses YamlDotNet 18.1.2, which includes the fix for GHSA-r5w3-c3gf-w53h.

- Method-group binding reuses candidate identities across its two caches.
  Overload resolution reads explicit type arguments from syntax at most
  once per call, even when the list is empty.
- Generic pipe targets preserve explicit type arguments with or without
  parentheses. A partial list fixes the trailing types, and Raven infers
  the remaining types from the call. Failed extension constraints now
  report `RAV0320` when no overload applies.
- A piped value can now supply the first element of a `params` argument
  alongside explicit arguments. Piping into a property honors the setter's
  `AllowNull` and `DisallowNull` annotations.
- Conditional event assignment such as `button?.Clicked = handler` now
  reports `RAV0201`, explaining that events require `+=` or `-=`.
- Fixed postfix operator selection in block expressions. A non-final
  `counter++` or `counter--` statement now prefers a mutating instance
  operator even when the block supplies a value.
- Fixed missing getter checks for compound property assignments and missing
  accessor checks for `++` and `--`. These operators now update writable
  ref-returning indexers in place and evaluate the indexer once.

- An instance `init` accessor can initialize its declaring type's readonly
  instance fields. A static constructor can initialize its type's static
  getter-only auto-properties without exposing a setter.
- Fixed `with` method selection for imported `With` methods and parameters
  named exactly like their properties. Inaccessible getters and open generic
  update or clone methods no longer prevent a valid fallback.
- Fixed `with` expressions that allowed writes to readonly fields or
  properties without an accessible setter on record clones. A replacement
  expression can no longer write an unrelated object's init-only property.
- Object initializers now reject static members, inaccessible setters
  and events, and writes to unrelated init-only properties inside value
  expressions. Compound entries require an accessible getter and report
  `RAV0154` when the property has none.

- Fixed missing `RAV0905` diagnostics for required members on constructed
  generic types, their derived types and imported .NET types. Assignments
  inside a child initializer no longer satisfy a parent's requirements.
- Fixed spurious `RAV0305` errors for generic constructors when a named
  argument differs in casing or the target uses a method type parameter.
  Vector constructors also no longer infer element types from matrices.
- Fixed incorrect results and invalid .NET IL when comparing a nullable
  struct with the null literal using `==` or `!=` in either order.
- Fixed `RAV2200` for untyped lambdas passed to a `params` delegate
  collection. A single callback and later callbacks in an expanded
  argument list now receive the element delegate's input types.
- Fixed callback inference in pipes and extension calls when repeated
  type parameters in the receiver disagree. The callback no longer
  inherits the first conflicting type.
- Fixed generic argument inference retaining partial type bindings after
  a receiver mismatch or inferring an element type from an array of the
  wrong rank.
- Fixed a spurious `RAV1503` on async lambdas when an incompatible
  `Task<T>` overload appeared before one matching the lambda result.
- Fixed lambda parameter inference in piped calls to overloaded functions
  with expanded variadic arguments. A valid call could report `RAV2200`
  even though its direct equivalent compiled.
- Fixed lambda parameters that lost an explicit `ref`, `in` or `out`
  modifier. The inferred delegate now preserves the passing mode, and
  assignments to `out` parameters no longer produce a read-only error.
- Fixed lookup of recursive names inside named function expressions.
  Queries in the body can still find the function after binding or overload
  resolution, while the name stays local to the expression.
- Fixed optional arguments with boxed enum defaults. The compiler preserves
  the enum's underlying integer type, including unsigned 64-bit values above
  `long.MaxValue` that previously caused an overflow.

- Fixed a null reference when binding an omitted `CallerFilePath` argument
  on a detached syntax node. The compiler now supplies an empty path.

- Fixed invalid .NET code when a constructor call combined a null argument
  or omitted null default with another argument that required temporary storage.

- Fixed invalid .NET code when async field tracing was enabled on static
  methods. Trace labels now preserve literal braces and identify the
  originating async method even during state machine initialization.

- Fixed .NET fallback emission for `?` in user-defined `MoveNext`
  methods that resemble async state machines. Earlier operands no longer
  remain on the stack across a propagation return.

- Fixed .NET `stackalloc` for spans of source-defined structs and invalid
  code when stack allocation follows an earlier argument or binary operand.

- Fixed invalid .NET code when a later tuple element returns early or
  enumerates a spread or comprehension. Tuple elements still evaluate
  once from left to right.

- Fixed .NET emission of conditional calls such as `receiver?.Read([...items])`
  with spread, comprehension or block arguments. A null receiver skips
  argument evaluation.

- Fixed overloaded `==` and `!=` on nullable value types. Operators that
  explicitly accept nullable operands now receive nulls directly.

- Fixed .NET pointer addition evaluating the pointer first in
  `offset + pointer`. Binary expressions also preserve the left operand
  when a spread or comprehension on the right needs enumerator cleanup,
  preventing an `InvalidProgramException`.

- Fixed .NET constructor calls with a `ref` or `out` argument followed
  by a spread. They now preserve the caller’s storage when lowering saves
  the arguments in temporaries.

- Fixed expanded .NET `params` collections that lost elements or produced
  invalid code with span factories and source-defined element types.
  Spreads into `ImmutableArray<object>` now insert each element.

- Dictionary entries, keyed spreads and dictionary comprehensions now
  report `RAV1000` for a missing key or value. Previously, `[:]` could
  compile into an invalid call to `Add`.

- Fixed invalid .NET code when nested spreads run in constructors,
  dictionary entries, comprehension selectors and assignment values.
  Calls with a spread now preserve writes to earlier `ref` arguments.

- Fixed .NET spreads and comprehensions that left disposable enumerators
  open after completion or an exception.

- Fixed invalid .NET code for dictionary literals with struct receivers
  or non-void `Add` methods. Dictionary spreads now apply implicit
  conversions to both keys and values.

- Fixed a .NET runtime crash when a collection literal called a
  mutating `Add` method on a struct, including through a spread.

- The .NET emitter now checks the `IEnumerable<T>` parameter when
  selecting `CreateRange` for immutable sequence slices and immutable
  list literals.

- Fixed neoCLR emission for assignments through a `ref` parameter when
  the assigned value can return early. The return skips the write.

- Fixed a .NET `InvalidProgramException` when assigning through a
  reference and the right-hand side can return from the method. The
  destination is evaluated once, including on the early-return path.

- Fixed .NET assignments to nested struct fields. The receiver runs once
  before the right-hand side, even when the latter returns early or
  replaces the object containing the struct.

- Fixed .NET async field reads on user types whose names contain
  `DisplayClass`. Accessing an inherited field on another object now
  reads that object even after suspension.

- Fixed .NET property and indexer reads and writes through constrained
  generic array elements. A derived class array viewed as an interface
  array no longer throws `ArrayTypeMismatchException` during access.

- Fixed portable lowering of interface-constrained calls on instance
  fields and array elements. The neoCLR interpreter preserves struct
  element mutations. The tested neoCLR JIT still rejects named struct
  array addresses.

- Fixed .NET interface calls on generic struct locals, by-value parameters,
  writable fields and array elements losing mutations between calls.

- Fixed an unwanted compiler dependency in .NET 10 assemblies containing
  closed classes. Internal compatibility markers no longer override the
  embedded closed hierarchy attribute.

- Macro fragment hints now report each authored local declaration once
  and skip parameter declarations in the macro header.
  Sequence element inference no longer depends on interface order when
  competing sequence contracts have different element types.

- 2026-12-28: On neoCLR, unions can implement interfaces using named associated-type bindings in the union body, including interfaces imported from another assembly.

- Macro expansion preview headings use the invocation syntax shown in the editor, including freestanding macros such as `html! { ... }`.

- 2026-12-28: Experimental neoCLR project builds load host macro project references and emit classes generated by namespace-member macros. The native-enabled language server also supplies the compiler API when building a host macro project. Show Macro Expansion renders statement expansions such as inline HTML alongside expression expansions. Editor fragments infer the element type of neoCLR iterable collections and display a type hint for the loop variable. Editor diagnostics preserve enclosing locals when a for loop is rebound after a hint request. Statement macros have no expression result type, so the invocation name supports hover.

- Integer constant patterns now compare `nint` and `nuint` values at native
  width on .NET and neoCLR. Invalid integral constants such as `-1` for
  `nuint` and `256` for `byte` produce RAV2102 during binding.
- .NET now emits decimal constant fields and optional decimal parameter
  defaults without crashing. Reflection and separately compiled Raven
  consumers preserve the sign, scale and all 96 bits of the significand.
- neoCLR now emits nested `when` guards in patterns, including comparisons
  against the matched value and Boolean expressions using earlier captures.

- Union case patterns now skip payload getters for bare discards on both
  .NET and neoCLR. Typed discards still check the payload type.

- On .NET, matching a boxed tuple through `ITuple` now skips indexer
  calls for bare discards, just as sequence patterns do.

- Tuple patterns preserve declared element types when comparing numeric
  constants. For example, `(42, 42)` matches `(42L, 42.0)`. Native neoCLR
  emission now supports fixed-arity structural tuple patterns.

- Numeric constant patterns now match compatible integer literals against
  floating-point values and, on .NET, nullable integers and decimals.
  A NaN constant matches a NaN of its type, including boxed and nullable
  values on .NET.

- Ordered numeric patterns now exclude NaN and missing nullable bounds
  on .NET. neoCLR supports floating-point comparisons and ranges using
  the same numeric operators.

- Whole-pattern captures now retain the original struct when a .NET
  `Deconstruct` method mutates its receiver. neoCLR now supports these
  captures for supported instance deconstruction patterns.

- Fixed .NET property patterns overwriting a closure's earlier capture
  when a later value passed the type check but failed a member check.

- Fixed .NET dictionary patterns capturing an invalid value when the
  dictionary is a struct. A whole-pattern capture now retains the original
  value even if a lookup mutates its receiver.

- Sequence patterns check the length before indexing and skip discarded
  positions. .NET matching and deconstruction now read indexable collections
  directly and copy only selected segments. A failed match stops further reads.

- Fixed a .NET declaration pattern overwriting a value captured by a
  closure when a later loop iteration failed the type test.

- Fixed .NET union matching and propagation retaining an open extractor
  method when the runtime carrier has concrete generic arguments.

- Fixed .NET emission so a custom portable PDB filename survives final
  assembly rewriting. CodeView records the filename without its directory.

- On neoCLR, a Result-returning Main prints `FormatError()` for a failure implementing `System.Error`, including causes and one available stack trace. Other non-null failures use `ToString()`.

- Fixed .NET calls to imported generic methods on generic types when the
  caller supplies different type parameters for the owner and the method.

- On neoCLR, mixed-error Result member chains preserve both failures at their most specific shared diagnostic interface. The fixture also covers structural union alternatives propagated with `?`.

- Fixed .NET portable PDB alignment for assemblies that declare methods but
  contain no method bodies. Each declaration now gets an empty debug row.

- Fixed compiler setup failing when an unrelated assembly loaded in the .NET
  host has unreadable identity metadata. Directly registered assemblies still
  require a readable identity.

- Fixed .NET P/Invoke emission when `DllImport` omits `EntryPoint`. Imports now
  use the method name and preserve .NET signature and character set defaults.
  Unrelated attributes named `DllImportAttribute` remain ordinary attributes.

- Restored internal access for the neoCLR metadata adapter when the Raven
  compiler assembly supplies the imported Self and associated type contracts.

- Fixed .NET emission dropping methods from classes whose base type has a
  name such as `Example.System.Enum`.

- Fixed .NET emission adding an enum backing field and sealing ordinary
  classes that inherit from a user-defined class named `Enum`.

- Fixed .NET closure fields losing nullable annotations and fixed array
  lengths when capturing parameters or locals.

- Fixed .NET emission failing with an ambiguous match when an imported
  interface overload differed only in generic arity.

- Fixed .NET emission marking ordinary class methods virtual when their
  signatures matched private or sealed interface helpers.

- Fixed .NET generic extension markers missing their type parameters.
  Reflection can now close the marker and read its receiver signature.

- Fixed duplicate .NET extension markers on methods and property accessors.
  Extension discovery signatures now preserve optional defaults and parameter
  and return nullability.

- Fixed nested sealed hierarchies losing direct cases when sibling types
  were discovered. On .NET, hoisted cases from identically named generic
  hierarchies now retain their enclosing type path in metadata.

- Fixed .NET struct unions sometimes overlapping a managed reference with
  another payload when two cases used different constructions of the same
  generic struct. Layout selection now works in either case order.

- Fixed .NET delegate `Invoke` losing nullability, tuple element names
  and fixed array lengths on parameters and return values.

- .NET extension property emission now checks each accessor independently
  so a previously registered getter cannot cause the setter to be skipped.

- Fixed .NET collection literals backed by arrays evaluating spreads ahead
  of ordinary elements and copying later mutations of a shared source array.

- Fixed .NET array reads, writes and element references using the wrong
  length when evaluating a `System.Index` argument replaced the array variable.

- Fixed open ranges such as `let tail = 2..` consuming the next statement
  after a newline or semicolon.

- Fixed method groups returned by expression-bodied methods losing their
  declared delegate type. On .NET, delegate adapters now preserve by-reference
  arguments when another argument or the result needs boxing.

- Fixed the .NET lambda emitter's open `Func` fallback for 16 inputs plus
  a result. Lambda and method-group emission now share delegate constructor
  lookups within each compilation output.

- Fixed .NET 11 runtime async returning incorrect values or throwing when
  awaiting `Task<int?>`, `ValueTask<int?>` and their configured forms.
  Await helpers now preserve nullable value types.

- Recognize neoCLR nominal callable declarations without a visibility modifier, recover at the next declaration after a missing arrow, and report RAV0480 in file diagnostics on .NET.
- 2026-12-27: On neoCLR, named methods bind directly to nominal callable parameters, including bound instance receivers. Closures and async methods can retain nominal callables by value.
- 2026-12-27: Emit and import native TypeDef invocation signatures for generic and non-generic nominal callables on neoCLR. Lambda binding, direct calls and hover use the declared callable identity. Rebuild consumers of the earlier experimental attribute encoding.

- 2026-12-27: Native propagation binds the configured interface’s associated Output and Residual by name. Native emission supports associated interface bounds defined in the same source file as a generic method.

- 2026-12-27: RavenDoc type-page signatures include public visibility, the declared base class and direct interfaces before any generic constraints. Implicit Object is omitted (#1297).

- 2026-12-27: RavenDoc renders native associated type declarations, conformance bindings and interface member projections from compiled metadata.

- 2026-12-27: Raven’s neoCLR target supports interface associated types, conformance bindings and projections such as `T::Error` in generic readers of compiled libraries. The .NET target diagnoses use of this feature.

- 2026-12-27: the neoCLR target carries an interface’s `where Self: struct` requirement across assembly boundaries and applies its value-type guarantee to constrained generic callers. Native generic callers can also use an imported closed bound such as `ValueContract<int>`. An unsupported receiver clause or target is diagnosed.

- Fixed match expressions treating `typeof`, `sizeof`, `nameof`, and `default`
  after `=>` as the start of another arm.

- Fixed .NET script submissions failing when an automatically discovered
  assembly disappeared after default options were initialized. Explicit
  references are still passed through unchanged.

- Fixed .NET emission of lifted conversions from nullable source-defined
  structs. Converting `Measure?` to `int?` now calls the conversion operator
  only when the source has a value.

- Updated .NET emission for explicit cleanup locals. Exits walk enclosing
  scopes from the inside out and dispose each scope's locals in reverse
  declaration order without allocating a temporary array.

- Fixed invalid .NET constructor references in generic method bodies.
  A `try` expression returning `Result<T[], Exception>` could throw
  `BadImageFormatException` when invoked.

- Fixed generic async state machines changing rank-one non-vector arrays
  (`T[*]`) into vectors (`T[]`) when substituting type parameters.

- Fixed enum casts in constant parameter defaults. An out-of-range constant
  now reports the arithmetic error without a second nonconstant-default error.

- Fixed a .NET compiler crash on unqualified static property reads in
  compound assignments.

- Fixed the getter name for the embedded .NET `FixedLengthArrayAttribute.Length`
  property. Reflection now reports `get_Length` instead of `get_Size`.

- Fixed .NET reflection failing to load generic iterator state machine
  attributes when a source type parameter appeared in the type name.

- Fixed nullable reference annotations on .NET tuple elements beyond the
  seventh so reflection sees the same nullability as an equivalent C# tuple.

- Fixed .NET attribute arguments declared as `object` losing their enum
  type or the element type of an empty array.

- Fixed unverifiable .NET code for `System.Array.Length` and implicit
  property access on user types named `Array`.

- Fixed .NET emission of `where T: struct` on types and methods so reflection
  reports the `System.ValueType` bound alongside the existing constraint flags.

- Fixed .NET generic method bodies losing concrete aliases beneath signature
  placeholders or reusing an earlier method's runtime type argument.

- Fixed nested .NET closures losing an enclosing generic parameter binding
  when both closures use the same runtime type.

- Fixed .NET member builder key comparison when one substitution is
  uninitialized and the other contains type arguments.

- Reduced temporary allocations during .NET generic type resolution and
  wide tuple construction.

- Fixed .NET constructor and member builder caches reusing a previous
  binding of a method type parameter, including inside array arguments.

- Fixed .NET signature lookup missing substituted methods or returning
  constructors on open generic types. Constructor lookup now preserves
  by-reference passing when substituting a type parameter.

- Fixed .NET generic member remapping selecting the wrong by-reference
  overload or losing constructed method arguments when the declaring
  type changes.

- Fixed .NET carrier extraction throwing on generic method placeholders
  or selecting a nested case with incompatible generic arity.

- Fixed .NET member remapping missing nested method type parameters
  and throwing when inspecting signature placeholders.

- Fixed .NET lookup of imported methods and constructors losing generic
  arguments that appear only on the declaring type.

- Fixed .NET member lookup rejecting renamed generic parameters and throwing
  on unrelated generic definitions with incompatible arity or constraints.

- Fixed .NET emission of imported generic overloads with different constraints.
  Raven now checks the selected signature before applying generic arguments.

- Fixed .NET reads and writes through imported `T[*]` fields with nonzero
  lower bounds. The emitted field reference now retains its array shape.

- Fixed typed reference patterns on .NET accepting null when the input and
  pattern had the same non-nullable static type.

- Restricted vector operations, including from-end indexing and slicing, to
  actual vectors. Invalid indexing in a return expression no longer reports
  an additional conversion error for the receiver.

- Added `ArrayTypeSymbol.IsSZArray`. .NET reflection import now distinguishes
  vectors from other rank-one arrays and preserves array rank when applying
  nullable element annotations.

- Fixed .NET generic substitution for swapped owner parameters, method
  signature placeholders and non-vector rank-one arrays from PE modules.

- Fixed .NET method signature matching for same-named nested types in
  different owners and for vector versus non-vector rank-one arrays.

- Fixed .NET parameter flags advertising a default constant for
  `Type.Missing`. Explicit null defaults still carry a constant.

- 2026-12-26: RAV9034 checks ignored System.Result and System.Optional values in default mode, including a carrier left after propagation. Propagation and unwrap-or-fail handle the outer carrier. An ordinary extracted value in non-tail statement position needs no discard. A remaining Result or Optional still requires handling. The native project driver now runs this analyzer before emitting.

- Fixed .NET script continuations loading earlier submissions into the default
  assembly context. Concurrent runtime compilations no longer inherit script
  metadata files that can disappear when a session closes.

- Fixed invalid .NET calls when an object initializer precedes an omitted
  nullable reference argument, and when an async method passes an implicit
  instance field by reference after awaiting.

- Fixed `RavenCompiler.Compile<TDelegate>` and `compile<TDelegate>!` dropping
  nested type names such as `List<int>.Enumerator` in .NET delegate signatures.

- Fixed overload lookup dropping methods whose parameter types differ by
  pointer depth. Calls such as `builder.Append(',', 2)` now select the
  character overload on .NET.

- 2026-12-26: Method inference can recover a missing type argument from a unique invariant interface bound on .NET and neoCLR. Such candidates participate in normal overload ranking. Native emission retains the method-scoped parameter of an imported unary interface bound.

- Fixed array creation queries throwing when projected onto an invocation
  without arguments. Array lengths, spread operands, dictionary entries and
  comprehension children now have parent links on typed access.

- Fixed duplicate visits to declaration pattern captures. Typed child queries
  on composite patterns now establish parent links before traversal.

- Fixed comparison patterns reporting expression kinds instead of operator
  tokens when projected with enclosing syntax. Lambda bodies, union case
  arguments, match children and logical, constant, comparison and `is` pattern
  operands now have parent links before traversal.

- Fixed missing parent links when reading typed children of loops, tuples,
  locks, try statements, catch clauses and try expressions. Projecting
  control flow with only enclosing syntax no longer throws.

- Fixed object initializer entries reporting the entire initializer as their
  source. Object creation, initializer, assignment and `with` operations now
  establish parents on typed child access. A `with` query with only enclosing
  syntax no longer throws.

- Fixed parent links for array and indexer access, stack allocation counts,
  indexes and ranges. Index and range operations no longer throw when
  projected with only enclosing syntax.

- Fixed missing operation parent links when reading conditional branches, call
  receivers, arguments or await operands before traversal. Await queries with
  only enclosing syntax now return an absent operand without throwing.

- Fixed operator queries throwing when only enclosing syntax is available.
  Reading an operand or member receiver now establishes its parent before
  operation tree traversal.

- Fixed .NET type loading when a derived class introduces an interface and
  inherits its public method or property accessor from a base class,
  including one compiled in a separate assembly.

- Fixed positional records declaring duplicate storage when the derived
  record is compiled before its base in another source file.

- Fixed portable record copying when the base type also declares a constructor
  taking the same type by reference. Only an accessible by-value copy
  constructor participates in base initialization.

- Fixed missing parent links when analyzers read conditional jump conditions
  or interpolated string parts before traversing the operation tree.

- 2026-12-26: Record classes declared in another assembly can now be extended and copied through the imported base type. Each derived clone keeps its subtype and calls the parent copy constructor before copying its own fields.

- Fixed invalid casts when declaration and control-transfer operations have
  only enclosing syntax. Typed child access now establishes the same parent
  links as operation tree traversal for these nodes.

- Fixed an invalid cast when projecting a bound stack allocation with
  enclosing syntax. The operation retains its kind, type and source location.

- Fixed duplicate cache-hit counts for `GetSymbolInfo` on previously
  resolved symbols. Bound-node hits remain separate from symbol mapping hits.

- Fixed `TryGetSymbolInfo` returning unresolved method candidates when a
  delegate type selects an overload. Macro parameters also no longer hide
  same-named members in symbol queries.

- Fixed a false RAV0269 when a call forwards an `out` parameter and its
  result is assigned to a local or discarded. Short-circuited calls still
  require assignment on paths that skip the call.

- Fixed block namespace functions leaking into executable file scope.
  Qualified calls and file-local functions with the same signature now
  resolve independently.

- Fixed loop variable and sequence pattern queries that inferred element types
  from unrelated types named `IEnumerable` or `IAsyncEnumerable`.

- Fixed symbol lookup for target-typed member names such as `.CPU` when
  a local has the same name and diagnostics have not run yet.

- Fixed symbol queries that returned a same-named lambda parameter for a
  member name. `TryGetSymbolInfo` now rejects foreign syntax nodes before
  lookup and identifies the invalid `node` argument.

- 2026-12-26: The portable emitter constructs reference collection literals with their parameterless constructor and bound addition method, evaluating each ordinary element once in source order. This supports the inferred lists used by the Hebrew calendar formatter.

- 2026-12-26: Native emission accepts virtual slots on direct nested cases of a closed class family, including their synthesized record clone overrides.

- 2026-12-26: Added the uninhabited type `!`. Direct .NET method returns use `[DoesNotReturn] void`, generic arguments use `Raven.Never` from Raven.Core, and neoCLR signatures use `System.Never`. The bootstrap compiler rebuilds the full native core, and the Never sample runs against that image on both the interpreter and JIT. String range access now resolves the declared neoCLR indexer when no slicing helper is present. This clears the six binding errors in the native core source build.

- 2026-12-26: Native neoCLR tagged interpolations share one template shape with decoded segments and their raw source spelling per site and capture new values in evaluation order. The bootstrap instruction deconstruction test covers the optional template-site field.
- 2026-12-26: On .NET, direct interpolation with holes can select a custom interpolated string handler overload. A trailing constructor `out bool` can skip every append and hole while still calling the receiving method. A FormattableString or IFormattable destination captures the composite format and evaluated arguments for later culture-specific rendering. Paired .NET and neoCLR samples inspect positional arguments and named fields before rendering one capture in invariant and Swedish cultures.

- Constant queries now reject expressions from another syntax tree before
  evaluation and consistently identify the invalid `expression` argument.

- 2026-12-26: On neoCLR, a target-typed interpolation can capture its parts and original arguments in System.Text.FormattableText (previously InterpolatedText) for deferred rendering and structured logging. Capture requires an explicit Object provider and a matching assembly. Direct interpolation with holes prefers the capture overload when an otherwise equally good string overload exists. Guarded extension calls can skip hole evaluation before capture.

- Fixed delegate type queries for reordered named callbacks returning
  another parameter's signature before and after invocation binding.

- Fixed lambda symbol queries losing explicit parameter defaults before
  the lambda body was bound.

- Fixed nested pattern symbol queries that resolved a missing union case
  against an enclosing match instead of the value being tested.

- Fixed `GetSymbolInfo` returning a same-named type for an enum constant
  in a pattern before diagnostics ran.

- Fixed semantic-model extension method lookup for parenthesized receivers
  such as `(5).Pick(1)` before the containing body has been bound.

- Method macro clauses now require the same adjacent bang as other macro
  invocations. Spaces and comments between the name and `!` prevent a clause.

- Fixed unverifiable .NET code for indexing read-only spans and iterating
  spans. Both operations now use the runtime indexer.

- Fixed neoCLR interpolation writer selection when metadata lookup returns
  a type without an owning assembly. The compiler now falls back to the
  ordinary string library calls.

- 2026-12-26: Braced interpolation holes accept alignment and format text. neoCLR uses the runtime UTF-8 writer when available. Plain holes preserve ordinary display and left-to-right evaluation.

- Block-bodied methods in type declarations accept attached macro clauses such as
  `requires! quantity > 0`. Compact macros and class providers receive the
  authored condition and can rewrite the method through the attached macro API.
  The `requires!` example checks its boolean condition before expansion and
  reports type and operand errors at the clause.

- Fixed constructor lookup for interfaces. Querying an invalid call such
  as `Foo()` when `Foo` is an interface no longer adds a public constructor
  to the interface symbol.

- Fixed early semantic lookup of local and top-level functions called
  with explicit type arguments. For example, `Pick<int>(1)` now exposes
  the constructed generic method even alongside a non-generic overload.

- Fixed semantic queries that could report a definite return type for an
  ambiguous call when a local function and a top-level function shared
  a signature. Candidate lookup now preserves both declarations before
  and after binding.

- Fixed declaration-order-dependent return types in early semantic queries
  for overloaded method groups and calls inside callbacks. A pipe query
  now defers to full binding when its result still contains an unresolved
  type parameter.

- Fixed early semantic queries for generic extension calls such as
  `5 |> Echo("hello")`. When `Echo<T>(value: T)` returns `T`, the query now
  infers `string` from the written argument in both pipe and member syntax.

- Fixed semantic model lookup for piped extension calls that omit trailing
  optional arguments. An otherwise equivalent overload that needs no
  defaults takes precedence.

- Fixed a semantic model query that reported a common return type for an
  ambiguous call when the overloads returned unrelated types with the same
  name in different namespaces.

- Fixed semantic queries throwing when a user-defined `Result.Ok`,
  `Result.Failure`, `Result.Error` or `Optional.Some` case has multiple fields.

- Fixed a false `RAV0269` when a call writes one `out` parameter and its
  return value is assigned to another.

- Fixed a crash in overload resolution when the global binder has no
  semantic model for diagnostic cancellation.

- Fixed invalid .NET IL when a nested conditional call such as
  `root?.Child?.Touch()` was used as a statement.

- Fixed compilation setup retries reusing error, null and unit symbols
  from a failed attempt. Concurrent first queries now share a single
  instance of each symbol.

- Fixed .NET deconstruction of imported `System.ValueTuple` values
  leaving locals at their default values when no tuple projection was present.

- Fixed a .NET emission crash when a generic call passed a nullable
  reference type parameter with the same name and position as the called
  method's parameter, including `Volatile.Read` and `Volatile.Write`.

- Fixed `Compilation.GetEntryPoint` and entry-point diagnostics ignoring
  cancellation, including when a result was already cached. Top-level program
  synthesis now identifies a detached compilation unit in its argument error.

- Fixed ordinary and incremental binder lookup reporting a null dictionary key
  when a detached expression lacked a parent scope. The exception now identifies
  the syntax node. Explicit parent scopes remain supported internally.

- Fixed cached semantic diagnostic queries ignoring cancellation during
  nested access. Recursive requests during diagnostic collection now return
  an empty list when no completed result is available, preserving the
  non-null API contract.

- Fixed `GetExpandedDeclaration` returning stale syntax when a file read by a
  nested freestanding macro changed. Querying the expanded root first is optional.

- Fixed unverifiable .NET field reads and writes through generic receivers
  constrained to a class. Writes update the original object.

- Fixed `RAV1503` on a trailing postfix `match` in an iterator. Its arms
  can yield elements just like those of a prefix `match`.

- Fixed `AnalyzeDataFlow` rejecting statement ranges in block expressions
  and omitting initialized locals from assignment sets. Range queries now
  include reads in local initializers and preserve assignments on entry.

- Fixed control-flow analysis treating the target of a reachable forward
  `goto` as unreachable. An unreachable jump no longer makes a label in a
  selected statement range reachable. Duplicate labels now report `RAV2500`
  on the later declaration and preserve the first jump target.

- Fixed `AnalyzeControlFlow(firstStatement, lastStatement)` walking past the
  selected range in statement blocks and stopping too early in block
  expressions. A preceding return now makes the range start unreachable.

- Fixed async method lookup associating an overload with a sibling's state
  machine when their names and parameter counts matched.

- `SemanticModel.GetMatchExhaustiveness` now rejects foreign syntax before
  binding and identifies the offending match argument. Concurrent requests
  for a compilation's `NullTypeSymbol` now return the same instance.

- Fixed `SemanticModel.GetCapturedVariables` reporting the enclosing lambda's
  captures for a local function declared inside it.

- Fixed functions in namespace blocks losing their namespace when the same
  file contained executable statements. Qualified calls could report `RAV0234`.

- Fixed neoCLR explicit interface implementations rejecting native `Self` in
  method results and parameters, properties and indexer parameters. Binding
  retains the original interface member for metadata.

- Fixed record copy signature checks for primary constructors with a `ref`
  parameter and for constructors taking a nullable record struct.

- Fixed derived record equality selecting a generic or by-reference `Equals`
  overload. A constructor taking the record by reference no longer suppresses
  the copy constructor or breaks `with` during emission.

- Fixed missing `RAV0330` diagnostics when a concrete type nested in an
  interface omits a required abstract or interface member.

- Fixed missing diagnostics for incomplete partial methods, properties and
  events in nested types, including classes declared inside interfaces.

- Fixed union diagnostics after an attached macro changes the declaration
  form. A case-based replacement needs one case (`RAV2116`). A parenthesized
  replacement needs two variant types (`RAV2117`).

- Fixed attached macros on unions so introduced cases and replacement
  members participate in binding and diagnostics. Nested unions retain
  their own generated members. Removing an attributed case no longer
  causes a missing-symbol exception.

- Fixed `RAV2115` missing a union property with one automatic accessor and
  one computed accessor. Both accessors must supply implementations.

- Fixed union cases with only by-reference inputs generating an empty
  `Deconstruct()` method. Only stored payloads contribute outputs.

- Fixed generic union cases so tuple elements and function signatures use
  the case’s own type parameters. On neoCLR, cases now retain parameters
  referenced only inside structural tuples and functions.

- Fixed parenthesized partial unions losing alternatives after the first
  declaration. Each part now contributes its payloads once, including when
  several parts appear in one file.
- Fixed partial unions nested in classes so their declarations share one
  union symbol. Partial unions now use one discriminator field, and a
  `ToString` override in another part suppresses the generated method.

- Fixed partial declarations so matching generic interfaces no longer
  report RAV0603 and partial unions no longer report RAV0332 for `partial`.
  A conflicting `ref` or `readonly` modifier no longer causes diagnostics
  on later struct parts that agree with the primary declaration.
  Declaration passes now visit source models in compilation order.

- Fixed early type lookup inside nested interfaces. The first declaration
  pass now registers their nested types even before diagnostics run.

- Fixed `GetDeclaredSymbol` for enums and their members. Queries now return
  the registered type and constant fields before and after diagnostics.

- Fixed delegate parameter queries to return the corresponding `Invoke`
  parameter for both nested and namespace-level delegates.

- Fixed extension method lookup to count the implicit `self` parameter only
  on instance methods. Generic method type parameters now resolve to their
  own symbols inside generic extensions.

- Fixed `GetDeclaredSymbol` for operators and conversions in generic extensions
  so parameter queries preserve the declaring method regardless of query order.

- Fixed semantic queries that could bind a `static init` body to the instance
  constructor when both initializers were present.

- Early symbol queries now resolve escaped nested namespace names consistently
  with full declaration binding.

- .NET now emits verifiable null checks for reference-constrained `T?`
  in `is null` patterns and `??=` assignments.

- Macro replacement lookup now distinguishes repeated occurrences of shared
  syntax and keeps mappings separate across syntax trees. A generated member
  can no longer redirect a query for the same syntax in another tree.

- neoCLR source-core builds now resolve escaped module names consistently
  when declaring types and values. The compiler no longer creates a second
  namespace named after the escaped spelling.

- With an explicit neoCLR async provider, metadata-name lookup now
  agrees with special-type lookup for the generic task, its builder and
  the state-machine interface. A same-named source declaration can no
  longer substitute for a missing provider.

- Constant argument conversion now uses checked arithmetic when a binder
  has no semantic model. Both .NET and neoCLR can classify these arguments
  without a null reference exception.

- Malformed method, function and indexer parameters now preserve skipped
  tokens and list positions. Semantic queries no longer encounter null
  parameters when an unexpected token follows a separator.

- A lambda local can shadow a parameter. Earlier references still use the
  parameter, and later references use the local in both semantic queries
  and compiled code. Raven continues to issue `RAV0168`.

- Parameters of local functions now report the same `ContainingType` as
  their declaring method, including functions inside nested types and
  functions declared alongside top-level statements.

- A top-level local named `args` now shadows the implicit command-line
  parameter after the declaration. Later references use the local’s type,
  and the compiler still reports the shadowing warning `RAV0168`.

- `RAV2706` now distinguishes functions, local functions and methods. It names
  property and indexer accessors using source terms such as `getter for 'Value'`
  instead of generated names such as `get_Value`.

- `SemanticModel.GetTypeInfo` now resolves target-typed parameter defaults
  such as `.Ready` and `default` before diagnostics run.

- Constructor delegation cycles across partial declarations now report
  `RAV0376` on every participating initializer regardless of file query order.

- Constructor initializers now prefer accessible overloads. Explicit and primary
  base calls report `RAV0500` when only a private constructor matches, preventing
  a runtime access failure. Same-type delegation can still call private constructors.

- 2026-12-20: Nested dictionary and sequence patterns use the receiver narrowed
  by a type test. Sequence patterns can use inherited count and indexer members.
  Empty sequences match only empty inputs. The neoCLR target supports nested
  map lookups, indexed elements, ignored gaps, extraction and guards. Captured
  segments of neoCLR sequences and rank-one arrays produce ordered, independent
  element arrays.

- Fixed false `RAV0269` diagnostics when a successful match guard, a `for`
  collection expression or a guaranteed Boolean operand assigns an `out`
  parameter before a normal exit.

- Fixed async extension getters incorrectly reporting `RAV2704` for valid
  task-like property types. The compiler now checks the declared return type.

- Fixed shorthand property overrides bypassing checks for missing, nonvirtual
  or final accessors. The semantic model now links implicit overrides to their
  base accessors and preserves shorthand interface accessor identity on rebind.

- Fixed partial properties allocating an extra backing field. The implementation
  now determines storage in either declaration order.

- Fixed partial events synthesizing an unused backing field. Both declaration
  orders now share the custom accessors. Event declarations no longer report
  hiding for inaccessible base events or alongside a failed override.

- 2026-12-20: On neoCLR, dictionary entries can target `Map<string, V>` and
  `MutableMap<string, V>` with ordinal string keys. Empty target-typed maps
  and nested propagated values are supported.

- Array literals can propagate failures and unwrap values while building
  nested call arguments. Elements execute once in source order. A failure skips
  the remaining items and the enclosing call.

- Fixed explicit interface implementations accepting an incompatible member
  solely because its name was unique. Generic methods now match by type
  parameter position even when the implementation uses different names.

- Fixed the parser dropping the method type parameter list from explicit
  implementations such as `func Reader<int>.Read<T>(value: T) -> T`.

- Fixed expression-bodied indexers accepting weaker `scoped` contracts than
  their base or interface getter. Inaccessible indexers and failed overrides
  no longer trigger spurious hiding warnings.

- Fixed generic partial methods reporting missing parts when type parameter
  names differed. Both parts now expose the same method and value parameters.

- Fixed method binding in partial types reusing or removing a different
  file’s preliminary method symbol when offsets or parameter types matched.

- Fixed missing `RAV2812` diagnostics for arrays of ref-like elements nested
  inside nullable storage types and generic arguments.

- Fixed generic extension accessors retaining the container’s type parameters
  inside tuple receivers. The receiver now uses the accessor’s type parameters
  and preserves tuple element names.

- Fixed lost default values on delegate parameters. Calls can omit trailing
  optional arguments, and .NET consumers can read the defaults on `Invoke`.

- Fixed crashes on untyped delegate parameters. Namespace and nested
  delegates now agree on writable `ref` and `out` parameters and retain
  invalid `scoped` diagnostics after symbol queries.

- Fixed a crash when an operator or conversion parameter lacks a type.
  Raven now reports `RAV0921` at the parameter name and preserves the
  incomplete signature for semantic queries.

- Fixed missed duplicate method diagnostics (`RAV0111`) when declarations
  rename generic parameters used directly, in arrays or in generic types.
  Duplicate source methods now report the diagnostic on later declarations
  in compilation order.

- Fixed operator pairing across partial declarations. Checked operators,
  explicit conversions and truth operators now resolve each signature
  using its own imports and aliases.

- Fixed declared-symbol lookup for static constructors and overloaded indexers.
  Querying an accessor now returns the same method symbol as the owning
  indexer, including when queried before diagnostics.

- Fixed invalid .NET IL when a declaration pattern captures an object as
  a generic type parameter constrained to a reference type.

- Fixed method hiding warnings (`RAV0331`) for generic methods. Renaming
  a type parameter preserves the signature, while changing the number of
  type parameters creates a distinct overload.

- Fixed duplicate static constructors in static classes with field
  initializers, including partial declarations and explicit static initialization.

- Read-only property and indexer overrides can narrow their reference
  return type on targets supporting covariant returns.

- Fixed sealed class and interface `permits` clauses confusing types with
  the same short name in different namespaces.
- Fixed member lookup dropping overloads that differ by value versus
  by-reference parameters. Inherited generic methods with the same signature
  now match even when their type parameter names differ.
- Fixed RAV2110 on a partial match pattern when a later arm covers the
  remaining values of the same sealed hierarchy leaf.
- Fixed conditional calls such as `value?.Items<string>()` losing explicit
  type arguments and incorrectly reporting RAV1501.
- Fixed a compiler crash when an ordinary or extension indexer parameter
  lacks a type annotation. Diagnostics now point to the parameter name.
- Fixed early semantic queries losing init-only accessors, restricted setter
  visibility, implicit getters, async getters and interface dispatch flags.
  Event queries now retain accessor modifiers and the backing field created
  during full binding.

- Fixed `if ready then Start() else Wait()` and the corresponding `if let`
  form incorrectly reporting RAV1019 before `else`.

- Fixed preliminary member signatures selecting the wrong generic arity
  when a nested type or namespace contains both `Item` and `Item<T>`.
  Open generic imports now resolve source types across files on the first
  semantic query.

- Fixed early member queries losing function parameter types and reporting
  the element type instead of the collection for variadic parameters.

- Fixed variadic parameter declarations accepting unrelated types named
  `IEnumerable<T>` as collections. Declarations and calls now agree on the
  element type.

- Fixed enum parameter defaults reported through the semantic model.
  `default` now preserves the enum’s underlying integral type.

- Lambda parameters now use the same constant evaluation and conversion
  checks as named functions. Early semantic queries preserve the default
  value before the lambda body is bound.

- Fixed `GetDeclaredSymbol` returning the wrong owner for a local function
  parameter inside a single-parameter lambda.

- Fixed incremental semantic queries selecting an unrelated statement,
  enclosing block or parent binder after a method moved. Requesting the
  whole executable body also preserves later statement-only lookups.

- Fixed incremental lambda binding after an edit moves a method. A statement
  at the lambda's old position in another method can no longer supply its
  binding context.

- Fixed semantic queries reporting a lambda's provisional return type as
  the type of the lambda itself. Looking up a callback parameter in a chained
  call now works before querying the receiver or collecting diagnostics.

- Fixed token-tree macro type and symbol queries missing caller locals
  inside compound expressions such as `count + 1` and `count.ToString()`.

- Fixed incremental semantic queries losing locals when an edit moved
  an unchanged method. Reused declarations now point into the updated
  syntax tree at their new positions.

- Fixed .NET IL verification for reference-constrained generic safe casts
  and null coalescing, including `value as T ?? fallback()`.

- Fixed portable lowering throwing on detached bodies. Missing bodies
  and trees outside the compilation now produce a planning failure.

- Fixed nested lambdas losing outer variables when they call a local
  function or convert it to a delegate. This could produce incorrect
  results or invalid .NET assemblies.

- Fixed a compiler crash when portable lowering encountered an untyped
  empty collection in a prepared return. The planner now reports the
  unsupported expression at its source.

- Portable lowering now rejects incomplete instance field and structural
  function reads at the access site instead of dereferencing a missing
  declaring type or receiver.

- Portable delegate calls now enumerate arguments once and report an
  argument count mismatch at the call site. Function references handle
  methods without a separate original definition. Static calls avoid
  unnecessary temporaries for value blocks in the first argument.

- Fixed portable conversion lowering to check the neoCLR erased value
  carrier against the selected core assembly. An application type named
  `System.Runtime.Value` no longer qualifies by name alone.

- Portable operator lowering now accepts early returns in unary operands
  and the first evaluated operand of comparisons when the stack is empty.
  Checked negation needs target support for checked multiplication to do so.

- Fixed invalid .NET code when the right operand of an eager binary
  expression returns early. The left operand still runs exactly once.

- Fixed invalid .NET code when a checked integer negation operand returns
  from its enclosing method. Negating the minimum signed value still overflows.

- Portable lowering now reports missing or ambiguous `System.Index` and
  `System.Range` construction members at the source expression. It ignores
  generic factories, by-reference parameters and incorrect return types.

- Fixed neoCLR failure-function lookup so ambiguous namespaces or
  functions report an unsupported runtime contract instead of throwing.

- Fixed portable lowering of early returns inside the operands of `??`
  and conditional access on `Optional` and `Result`. A failed member
  evaluation also releases its temporary payload binding.

- Portable statement lowering reports an untyped expression at its
  statement and preserves diagnostic details when a type is missing.

- Fixed portable lowering of a deconstruction assignment whose initializer
  can return from the enclosing method before calling `Deconstruct`.

- Portable assignment lowering now reports an instance field with no
  containing type as unsupported before evaluating the receiver or value.

- Portable lowering now rejects untyped operator operands before
  evaluation and skips return-signature analysis for non-unit call
  results during unit materialization.

- Portable lowering rejects untyped receivers and instance property
  accessors without a containing type. Nested parentheses around a value
  receiver no longer repeat the target checks for each level.

- Portable array lowering now reports an untyped index as unsupported
  instead of throwing while inspecting its type.

- Fixed the scope of output locals declared in the subject of an `if let`
  or `while let` statement. They remain available after a failed match.

- Fixed .NET interface calls on generic `ref` and assigned `out` parameters
  that lost mutations to struct receivers by calling a temporary copy.

- Portable union pattern planning now uses the element type of by-reference
  payloads and reports ambiguous extractors or case properties as unsupported
  instead of throwing during lookup.

- Portable grapheme comparisons now allow an early return in the left
  operand at an empty-stack statement boundary. Literal patterns and binary
  comparisons both decline ambiguous character equality methods.

- Portable pattern lowering now declines ambiguous object or string equality
  contracts instead of throwing when metadata supplies multiple matches.

- Portable lowering now rejects tuple reads with no matching element before
  handing the plan to a backend. Tuple writes already enforced this check.

- Portable call lowering now checks that an instance receiver has a known
  reference type before saving it across an argument block. An untyped
  receiver no longer triggers a null dereference in that check.

- RAV1508 no longer suggests removing widening casts that determine an
  inferred variable type or the arithmetic performed before assignment.

- Portable lowering now accepts an early return in the left operand of a
  shift when evaluation starts with an empty stack. A return in the shift
  count still requires handling the pending left operand.

- Portable lowering now recognizes a return wrapped in parentheses inside a
  conversion and preserves conversions that still need to run.

- Portable constructor lowering now rejects mismatched bound `self(...)`
  arguments and ambiguous implicit base constructor targets before emission.

- On .NET, a lambda returned as `object` now remains a callable delegate.
  Only a conversion to `Expression<TDelegate>` builds an expression tree.

- Preserve a lambda block’s scope when lowering it as a statement and
  converting it back to an expression.

- When lowering matches and propagation in async code, retain each branch
  label’s owner or use the enclosing method or lambda if it was missing.

- Avoid storing the receiver and arguments twice when starting a classic
  async method with a heap state machine.

- Preserve the original block scope when a classic .NET async method uses
  a block expression as a statement or return value.

- Fix classic .NET async emission when a catch filter reads a method
  parameter after `await`. Suspended `try` expressions now retain the
  operand block’s scope and disposal locals.

- Classic .NET async state machines now release the saved awaiter before
  calling `GetResult`, including when the call throws.

- Preserve checked conversions in classic .NET async methods when operands
  move into state-machine fields. After `await`, `checked((byte)value)` now
  throws `OverflowException` for 256. Rewriting constructor arguments also
  retains object initializers.

- Fix references to hoisted variables inside match arms and nested patterns
  in classic .NET async methods and iterators.

- Conditional member access across a line break (`?` followed by a dot) composes
  compatible Result and Optional members once per link. Inner failures and
  absence now flow through the chain. Use explicit `Map` to preserve nesting.

- 2026-12-20: Fix a classic .NET async emission failure when passing a value parameter by address after `await`. Reads and addresses now use the same state-machine field.

- 2026-12-20: Lower conditional chains returning the same Result or
  Optional type in portable emission. Failed links skip member arguments.
  This enables multiline Neo.Web endpoint builder chains on neoCLR.

- 2026-12-20: Pass and return System.Ptr<T> directly in neoCLR native
  imports. Raven emits a managed adapter around a raw pointer import.
  This is qualified for the development interpreter.

- 2026-12-20: Restore nonempty Span and ReadOnlySpan literals on neoCLR
  after the borrowed type rename. The portable emitter uses an array and
  the library's implicit conversion. Empty literals still use default.

- 2026-12-20: Preserve initializer order and fixed storage information when classic .NET async lowering splits a declaration between locals and state-machine fields.

- 2026-12-20: Report invalid arguments inside nested constructor calls. Previously a suppressed conversion error could allow the compiler to emit a null argument.

- 2026-12-20: Rename neoCLR borrowed types to System.Span<T> and
  System.ReadOnlySpan<T>. Rebuild native consumers with matching metadata
  tools and libraries. Slice methods and .NET array copies are unchanged.

- 2026-12-20: Fix duplicate or missing extension arguments during classic .NET async lowering. Generic substitution now preserves propagation reasons and conditional-call flags.

- 2026-12-20: Fix invalid .NET IL when an async lambda reads a captured `self` after suspension. Preserve explicit receivers and static field reads. Auto-property backing fields no longer become captured locals.

- 2026-12-20: Preserve explicit field assignment receivers and receiver address requirements during .NET async iterator lowering. Static assignments no longer acquire an instance receiver.

- 2026-12-20: Preserve block scopes when inserting resume branches in classic .NET async state machines.

- 2026-12-20: Preserve nullable arguments on generic base classes across .NET assembly boundaries so overrides see the declared return type.

- 2026-12-20: Resolve constructor calls against accessible overloads before ranking conversions. A private exact match no longer hides a public applicable overload.

- 2026-12-20: Fix .NET runtime async lowering choosing `DisposeAsync` for a synchronous lambda’s `use` declaration when the enclosing method also declares a resource. The lambda now calls `Dispose`.

- 2026-12-20: Preserve the enclosing block’s scope when .NET async lowering adds a completion path for a suspending `catch` or `finally`.

- 2026-12-20: Route conditional branches that leave a protected block through its awaited `finally` in both .NET async lowering modes.

- 2026-12-15: Fix incorrect return values from synchronous lambdas nested in async methods without suspension. The outer method now wraps only its own returns.

- 2026-12-15: Reject escaping stack-backed and scoped values returned through `match` arms. Ref-safety analysis follows the arm result even when binding wraps it as a required value.

- 2026-12-15: Apply ref-safety checks to implicit suspension in `await for` and asynchronous `yield from`. Preserve catch-pattern locals across awaits in their handler.

- 2026-12-15: Fix async lambda receiver discovery when capture metadata lacks an owner. Lowering now finds `self` and generated closure fields inside body statements while ignoring nested functions.

- 2026-12-15: Bound await analysis now recognizes `await for` as a suspension point before loop lowering, even when the collection and loop body contain no explicit `await`.

- 2026-12-15: Document diagnostics and workspace analyzers now select the requested syntax tree or its own local macro projections. Distinct in-memory trees sharing a path no longer contribute each other’s diagnostics.

- 2026-12-15: .NET metadata import recognizes `nint` and `nuint` in explicit interface names. Private generic math implementations no longer hide public fields such as `UIntPtr.Zero`.

- 2026-12-15: Nonnegative `int` constants convert implicitly to `nuint`. Comparisons between equal native integer types now use predefined operators, avoiding invalid calls to static abstract interface members.

- 2026-12-15: neoCLR conversion classification now requires a known core assembly owner for `System.Runtime.Value`. Missing assembly information on both symbols no longer enables erased-value unboxing.

- 2026-12-15: Nested types such as `System.Container.Nullable<T>` no longer acquire the wrapper conversions of `System.Nullable<T>` merely from their name and namespace.

- 2026-12-15: `Compilation.ClassifyConversion` preserves `IsAlias` across repeated queries involving aliases and their underlying types, including aliases inside managed addresses.

- 2026-12-15: Covariant conversions from arrays, `Span<T>` and `ReadOnlySpan<T>` to `ReadOnlySpan<U>` now reject unconstrained element parameters. Span recognition uses the same top-level `System` type check as generic inference.

- 2026-12-15: Union construction now selects an exact alternative before an earlier widening conversion, including for imported carriers. For `Choice(long | int)`, an `int` retains its `int` alternative.

- 2026-12-15: Explicit union casts now require a matching closed output type. Classification and .NET emission select the same public `TryGetValue(out T)` overload when alternatives share a generic definition.

- 2026-12-15: **neoCLR only** — Native metadata imports now expose marked extension containers with static implicit or explicit conversion operators to shared conversion lookup.

- 2026-12-15: **neoCLR only** — Native record emission now distinguishes the synthesized equality getter from positional storage. Class initializers evaluate once in source order before the base call. Native field stores follow base construction.

- 2026-12-15: Portable lowering now initializes synthesized record struct default constructors without attempting to bind the record declaration as a method body.

- 2026-12-15: Extension conversion lookup now publishes a complete operator set atomically. Recursive queries and unfinished declarations no longer populate the shared cache with provisional results.

- 2026-12-15: User-defined conversion lookup now rejects equally good implicit operators declared on both the source and destination types. Repeated discovery of the same operator still counts once.

- 2026-12-15: Nullable value targets now preserve explicit numeric narrowing and user-defined conversions. On .NET, an explicit cast from `object?` to `T?` for a value type `T` preserves null and checks the boxed type.

- 2026-12-15: **neoCLR only** — Corrected conversion classification for open `ReturnType<T>` results. Conversion to `object` is implicit boxing and conversion back is explicit unboxing, including when `object` is annotated nullable.

- 2026-12-15: Fixed implicit delegate and array variance for generic code. Differing type arguments require a known reference conversion. An unconstrained `T` can no longer make `Func<T>` implicitly convertible to `Func<object>`.

- 2026-12-15: With array covariance enabled, explicit casts and `as` now support reference-array narrowing such as `object[]` to `string[]`. Implicit narrowing and changes of rank remain invalid.

- 2026-12-15: Explicit interface-to-array casts now recognize interfaces implemented by the target array. On .NET, `values as int[]` accepts `IEnumerable<int>` and returns null for a list.

- 2026-12-15: Fixed lifted user-defined `==` and `!=` on nullable value types. Both operands now run once, left to right, even when one has no value.

- 2026-12-15: Fixed unary and binary operator lookup in extensions. A static operator now uses the extension’s declared receiver even when only the right operand has that type.

- 2026-12-15: Compound assignment now accepts distinct right operand types for user-defined operators, string concatenation and pointer offsets. Object initializers preserve the selected operation, including lazy `??=` writes.

- 2026-12-15: Compound assignments through a managed reference now read and write the same element. Both `handle += n` and `*handle += n` update the referenced storage. A computed address is evaluated once.

- 2026-12-15: Conditional field and property assignments now use the same input nullability as direct writes, including imported `AllowNull` and `DisallowNull` metadata.

- 2026-12-15: The .NET reflection importer now exposes field custom attributes through `FieldSymbol.GetAttributes()`, including `AllowNull` and `DisallowNull` on assignment targets.

- 2026-12-15: Compound assignment through a writable reference indexer now evaluates the getter once and updates the returned storage. This includes .NET `Span<T>` and imported `ref` indexers. A `ref readonly` result still rejects assignment.

- 2026-12-15: Generic indexer access now reports RAV0121 when unrelated interface constraints provide equally applicable indexers. This also covers a single constraint inheriting both interfaces.

- 2026-12-15: Ambiguous indexer reads and writes now report RAV0121 once, without retrying lookup or adding a misleading missing-indexer or assignment error.

- 2026-12-15: Array reads and writes now report RAV0021 for a stored `System.Index` in any multidimensional coordinate, just as they do for `^1`. One-dimensional arrays still accept both forms.

- 2026-12-15: Array reads, assignments and compound assignments require one index per dimension. A rank mismatch now reports one RAV0021 diagnostic on the indexed expression.

- 2026-12-15: A conditional call whose target has no value type now reports the non-invocable member or invalid invocation diagnostic instead of attempting nullable lookup on a missing type.

- 2026-12-15: Conditional access on `Result` and `Optional` now matches complete case names and ignores static or by-value `TryGetValue` overloads. A case named `Okay` cannot stand in for `Ok`. Generic metadata names and historical case encodings remain supported.

- 2026-12-15: Postfix `?` now rejects explicit-only residual conversions with RAV1503. Returning a conditional access on `Result` uses the same residual check. Implicit conversions, including widening numeric conversions, remain valid.

- 2026-12-15: Typed guarded declarations now recognize `else` when the initializer continues after `=`, after an infix operator, or across `??` on the next line.

- 2026-12-15: Carrier discovery now skips `FromResidual` overloads that take the residual by reference. Both default .NET discovery and configured runtime contracts require a by-value factory.

- 2026-12-15: Conditional expression binding now restores shadowed locals and removes temporary pattern captures if binding stops during the condition or an early `else` branch.

- 2026-12-15: Dictionary spreads recognize source type parameters constrained to `IEnumerable<KeyValuePair<TKey, TValue>>`. Binding and .NET emission now select the same pair type for inferred and explicitly typed dictionaries.

- 2026-12-15: Spreads and comprehensions recognize `IEnumerable<T>` constraints and preserve generic items on .NET. A generic container that implements only non-generic `IEnumerable` now contributes `object` instead of its unrelated type argument.

- 2026-12-15: Inferred collection literals now report unusable construction providers during binding. A dictionary provider with only a comparer constructor, a private constructor or an inaccessible `Add` method no longer reaches emission as a valid dictionary.

- 2026-12-15: Common-type inference now stops on cyclic base-type metadata and still recognizes shared ancestors encountered before the cycle repeats.

- 2026-12-15: Collection-builder discovery identifies the attribute by metadata name and accepts static `Create` factories whose return type has no separate original definition.

- 2026-12-15: On .NET, `??` between two nullable instances of a source-defined struct now preserves the present value and evaluates the fallback only when needed. This also covers generic structs.

- 2026-12-15: Collection-builder specialization now uses the available named type when metadata omits its original definition. Ordinary elements next to spreads use the same expression conversions as other builder arguments.

- 2026-12-15: Guarded `let`, `val` and `var` declarations now parse property patterns, including a trailing capture of the whole matched value. The capture is available after the guard succeeds.

- 2026-12-15: Fixed-length array literal mismatches now report the declared length as expected and the computed element count as actual in `RAV0133`, including spreads.

- 2026-12-15: A `break` or `continue` that ends a block in a `match` expression now transfers control to the correct loop. The .NET compiler previously failed during emission for retained `for` loops.

- 2026-12-15: Typed `let`, `val` and `var` guards now accept contextual identifiers such as `add`, `remove` and `get`. The parser preserves the `else` clause and the typed binding.

- 2026-12-15: Dictionary spread binding now checks the number of generic arguments on imported `IEnumerable<T>` and `KeyValuePair<TKey, TValue>` contracts before reading them. Malformed contracts follow the existing invalid spread diagnostic path (`RAV2022`).

- 2026-12-15: Collection spreads and comprehensions now infer `T` from an implemented `IEnumerable<T>` even when the imported interface lacks a special-type marker. This matches `params` inference.

- 2026-12-15: Array literals whose known length exceeds 2,147,483,647 elements now report `RAV0385`. Counting constant ranges and fixed-length spreads no longer wraps or throws during binding.

- 2026-12-15: Dictionary comprehensions preserve outer locals in filters, keys and values when their names contain the iteration variable’s name. For example, binding `x` leaves `extra` intact.

- 2026-12-15: A bare generic type pattern such as `Box` now infers `Box<int>` from a nullable `Box<int>?` input, just like `Box box`. Explicit type arguments are preserved.

- 2026-12-15: Target-typed value patterns such as `.Empty` now accept the same static readonly fields and getter-only properties as qualified patterns. Missing members point to the source identifier.

- 2026-12-15: Range patterns now report `RAV1606` at each incompatible endpoint and retain both bounds and upper-bound inclusivity during error recovery.

- 2026-12-15: Declaration patterns preserve explicit type parameters such as `Box<T>` when matching a `Box<int>` input. A bare `Box` still infers `Box<int>`.

- 2026-12-15: Dotted property patterns now match through non-null nullable structs and reject inaccessible members and getters at each step.

- 2026-12-15: Union case patterns now report `RAV2106` when a non-`unit` payload is missing, including `.Ok()` on `Result<int>`. Use `.Ok(_)` to ignore the value. Generic case patterns now honor the declaration’s type parameter mapping when the parameters have been rebound.

- 2026-12-15: Named arguments in sealed hierarchy case patterns now bind by `Deconstruct` parameter name. Reordering arguments with different types no longer causes a false `RAV2102` or captures the wrong value.

- 2026-12-15: Nominal patterns now select a matching `Deconstruct` overload before reporting `RAV1612`. An earlier overload with a different number of outputs no longer causes a false argument-count diagnostic.

- 2026-12-15: Sequence segments now use the parsed integer literal, so `..0x2` consumes two elements. An oversized segment or combined width reports `RAV2001` instead of silently consuming zero elements or crashing the compiler.

- 2026-12-15: Sequence patterns and deconstruction now use the same public instance getters for length and integer indexing. Matching accepts `Length` as well as `Count` and rejects static or inaccessible getters. Directly indexable structs no longer require boxing through an interface.

- 2026-12-15: Dictionary matching and deconstruction now report `RAV1615` for repeated constant keys after built-in numeric conversion. User-defined key conversions no longer cause false duplicate diagnostics.

- 2026-12-15: Match exhaustiveness now rejects recovered deconstruction patterns with missing or extra arguments as proof of full coverage. This prevents a compiler crash on missing arguments and a false exhaustive result on extra arguments.

- 2026-12-15: Struct-union flow checks now use the values reaching loop exits when checking calls, returns and defensive match arms. This fixes missing and spurious `RAV0405`, `RAV0406` and `RAV2103` diagnostics after `loop`.

- 2026-12-15: Match arms now report `RAV2102` on dictionary value patterns that cannot match the dictionary’s value type, including `null` for a non-nullable value.

- 2026-12-15: A match-arm capture that shadows a local no longer hides the outer local in later arms or after the match. This fixes spurious `RAV0103` errors for match statements and both expression forms.

- 2026-12-15: Configured iteration now rejects an inaccessible element property or a malformed iterable without an element type through the existing `RAVT001` diagnostic. Default .NET lookup is unchanged.

- 2026-12-15: On .NET, `await for` and async `yield from` prefer a valid parameterless `GetAsyncEnumerator()` over an overload with optional parameters in either declaration order.

- 2026-12-15: Fixed .NET enumeration pattern lookup accepting inaccessible members and generic advance methods that cannot be called by `for` or `await for`.

- 2026-12-15: Fixed invalid .NET code for decimal range steps that could make a loop skip all its elements.

- 2026-12-15: Range loops now report `RAV2604` for zero-valued constant expressions and named constants in `by` clauses.

- 2026-12-15: Fixed pattern-based `for` loops shadowing source variables such as `__forPattern0` with compiler-generated iteration storage.

- 2026-12-15: Restored pattern scopes after cancelled binding of discarded conditionals and guarded declarations. Guarded declarations now check for conflicting binding keywords once.

- 2026-12-15: Fixed direct `yield` statements and expressions to use the iterator element type when binding constants and collection literals.

- 2026-12-15: Require a return value for a sequence-returning function without its own `yield`, including at `?? return`. A later sequence return no longer receives the iterator-only RAV2711 diagnostic.

- 2026-12-15: Require Boolean conditions in `catch when` guards and an actual exception type in typed handlers. Restore handler-local bindings even when binding is cancelled. Resolve thrown values against the target's exception type.

- 2026-12-15: Limit `if let` and `while let` statement captures to the successful body. Restore shadowed locals before `else` and after the statement, including when binding is cancelled.

- 2026-12-15: Keep `goto`, labeled `break` and `continue` within their function-like body. Semantic queries now return the exact jump target. Check `use … in` jump restrictions only during the explicit resource lifetime.

- 2026-12-15: Scope `use … in` resources to their nested block. Restore shadowed names on exit and discard pending cleanup registrations when block binding is cancelled.

- 2026-12-15: Bind every `let` and `val` initializer in source order when discards and named locals are mixed. Typed discards now use the same target typing and constant conversions as named locals.

- 2026-12-15: Preserve a local constant’s evaluated value when its declaration is queried before diagnostics.

- 2026-12-15: Reuse local declarations when a symbol references the whole declarator and the semantic query uses its identifier.

- 2026-12-15: Keep locals from distinct syntax trees separate during rebinding and type upgrades, even when their paths and source spans match.

- 2026-12-15: Parse top-level sequence assignments such as `[a, b] = pair` without treating their targets as attributes.

- 2026-12-15: Skip script result capture when the final bound expression has no type, avoiding a null dereference during binding.

- 2026-12-15: Script continuations now distinguish overloads whose parameter types differ by generic arguments, array shape or namespace when resolving an earlier submission’s emitted methods.

- 2026-12-15: .NET iterator and async state machines now emit verifiable calls to virtual base members through private compiler-generated methods on the derived class.

- 2026-12-15: Global type lookup now searches each referenced metadata root once on a miss, including when a semantic query suppresses source declaration completion.

- 2026-12-15: Source constraint binding preserves the position of missing type syntax so later failures still report on the correct type after a speculative lookup.

- 2026-12-15: On .NET, constructors that capture `self` in a lambda now initialize readonly properties through the original receiver, producing verifiable assemblies in Debug and Release.

- 2026-12-15: Generic constraint checks now substitute nested array and tuple elements consistently with inference. Inference also substitutes structural unions and neoCLR intersection types. Cancellation during constraint reconstruction propagates to the caller.

- 2026-12-15: Instance binders now use a shared compilation contract for type lookup, unsafe context and accessibility. Generic candidate lookup avoids an intermediate filtered sequence when scanning namespace members.

- 2026-12-15: Type resolution now points to the inner generic name and reports the required argument count (RAV0305) when a nested type such as `Container<Box>` omits arguments for `Box<A, B>`.

- 2026-12-15: On .NET, `left ?? right` now emits valid code when both operands have the same nullable value type. A present value, including zero, skips the fallback.

- 2026-12-15: Recursive type binding now captures the target runtime once per query and shares the same substitutions and import policy across nested type references.

- 2026-12-15: Type lookup collects imports and namespace declarations in one walk of the binder chain. Nested blocks no longer repeat the parent namespace search.

- 2026-12-15: Qualified type annotations now report RAV0305 when a unique generic declaration requires missing arguments. Nested lookup keeps the declaration for diagnostics and scans the requested members once.

- 2026-12-15: Generic and simple type names now share accessible and imported type lookup. The neoCLR binder resolves a single `ReturnType<T>` operand without building a generic argument array.

- 2026-12-15: Simple type lookup now defers arity diagnostics until accessible and imported alternatives have been checked. Generic definition checks reuse the resolved parameter and argument lists.

- 2026-12-15: Fixed false type ambiguity across import scopes. An unparameterized name now selects the sole nongeneric match even when another imported namespace defines a generic type of the same name.

- 2026-12-15: Parenthesized types now skip repeated target normalization and nullable policy checks for each grouping layer.

- 2026-12-15: Union and intersection binding now fills constituent arrays directly. Successful union binding skips diagnostic storage and preserves the existing target-specific representation.

- 2026-12-15: Tuple and function type binding now allocates diagnostic storage only on failure and builds parameter arrays directly. Nested diagnostics retain source order.

- 2026-12-15: Fixed neoCLR pointer type expressions so `*()` uses the same void element as a declaration when the runtime selects `System.Void` as unit. The default .NET target preserves unit.

- 2026-12-15: Fixed generic construction through a non-generic nested class. Members of `Outer<int>.Middle.Inner<string>` now retain the outer `int` substitution.

- 2026-12-15: Fixed generic imports with escaped namespace names, unqualified open types in the current namespace and multiple omitted type arguments. Missing open types now report `RAV2021` instead of being silently skipped.

- 2026-12-15: Generic argument binding no longer resolves `System.Object` as a placeholder for success. Diagnostic storage is allocated only when an argument fails.

- 2026-12-15: Fixed qualified lookup of non-generic types through metadata fallback and preserved ambiguous type candidates from the same scope.

- 2026-12-15: Fixed a .NET `MissingMethodException` when calling imported methods with nested generic parameter or return types containing primitive arguments.

- 2026-12-15: Nested type and method binding now honors enclosing type parameters when imports or substitutions are supplied. Direct cases of generic sealed hierarchies no longer capture root parameters in method bodies.

- 2026-12-15: Predefined type queries now return the compilation error symbol for invalid keyword tokens. Overload resolution recognizes `()` and ignores trivia inside qualified names when recovering explicit type arguments.

- 2026-12-15: Special-type queries made while loading references no longer require a global namespace or retain a provisional result after setup.

- 2026-12-15: Compilation setup now reloads references after a failed attempt so the new module does not retain imported assemblies from the failed metadata session.

- 2026-12-15: Fixed public metadata-name queries during import attempting to complete an unavailable source module. Ported source, macro and reference precedence to Raven.

- 2026-12-15: Fixed provisional reference lookups hiding types loaded later. Ported reference type selection to Raven and removed repeated name splitting and redundant assembly probes.

- 2026-12-15: Fixed .NET metadata, runtime and emission core getters returning null before the first compilation query. Native neoCLR metadata continues to reject reflection core access.

- 2026-12-15: Fixed fresh compilations returning null for Assembly and Module or throwing for ReferencedAssemblySymbols before a semantic query.

- 2026-12-15: Fixed first-query reference lookup throwing before target setup and concurrent global namespace reads observing incomplete reference imports in both compiler sources.

- 2026-12-15: Ported target initialization diagnostics and backend dispatch to Raven, including wrapped missing-member diagnostics.

- 2026-12-15: Ported source validation and compiler plugin preparation to Raven. Plugin emission reuses the signature compilation and builds one combined tree array.

- 2026-12-15: Ported local macro symbol lookup to Raven and removed the match list and per-tree semantic model adapter from C#.

- 2026-12-15: Ported local macro compilation control flow to Raven and removed the retained emission compilation from the C# bootstrap compiler.

- 2026-12-15: Prevented false macro dependency cycles for generated trees and retained equal diagnostic messages from different macro files.

- 2026-12-15: Kept valid local macros available when a sibling declared with a different macro form has a signature error.

- 2026-12-15: Kept local macro diagnostics attached to the current source tree after consumer edits when a broken declaration has a valid sibling.

- 2026-12-15: Fixed instance property dispatch for generic receivers on .NET and enabled indexer lookup through class and interface constraints.

- 2026-12-15: Invalidated incremental semantic results when array covariance, null narrowing or the neoCLR terminal failure contract changes.

- 2026-12-15: Fixed reuse of stale empty diagnostics when the current snapshot reports an error in an owner affected by a nested edit.

- 2026-12-15: Fixed incremental lookups on detached syntax nodes and distinguished transferred diagnostics from results computed in the current snapshot in reuse tests.

- 2026-12-15: Applied implicit constant conversions to simple assignments, including array and indexer writes and conditional assignments.

- 2026-12-15: Fixed invalid .NET delegates created from interface methods on generic receivers, including struct implementations.

- 2026-12-15: Fixed post-edit symbol queries that returned the constructor parameter for a promoted property such as `user.Name`.

- 2026-12-15: Preserved diagnostics when reusing a runnable file and separated diagnostic entries for distinct macro declarations.

- 2026-12-15: Fixed stale type information after removing and rebinding an expression at the same source location.

- 2026-12-15: Kept diagnostic visibility with each selected binding and made invalidation local to the syntax node in the C# and Raven caches.

- 2026-12-15: Fixed cross-document bound node matches and crashes while mapping deeply nested trees or union cases with absent arguments.

- 2026-12-15: Fixed false ambiguity between array values and method group factories in calls such as `ConcurrentDictionary.GetOrAdd`.

- 2026-12-15: Reused the empty semantic access lease for nested queries in the C# and Raven implementations.

- 2026-12-15: Preserved the first cached operation when GetOperation reenters binding for the same node. Unsuccessful queries remain retryable.

- 2026-12-15: Avoid private capture fields for unused primary-constructor parameters and those used only by base calls or instance field and property initializers. This can change struct layout and default equality. Rebuild consumers that rely on layout.

- 2026-12-15: Added typed operation visitor hooks and OperationWalker to both compiler libraries. Operations sharing an interface dispatch by kind.

- 2026-12-15: Fixed accidental notnull constraints seen by C# consumers of Raven generic types and methods on .NET.

- 2026-12-15: Annotated nullable literal and constant-pattern values in the operations API. Ported operation contracts, visitor bases and initial nodes to Raven.

- 2026-12-15: Port operation kinds and binary operator classification to Raven. The C# operation factory now selects the operation and its kind in one pass.

- 2026-12-15: Preserve property and event associations on generic backing fields. Assignments to private `val` and `var` properties through `self` now count toward constructor initialization, avoiding false RAV9006 warnings.

- 2026-12-15: Fix spurious conversion errors on local function returns inside lambdas. The compiler now reports the incompatible expression in the enclosing lambda once.

- 2026-12-15: Port iterator lambda return inference to Raven. Skip type collection during replay and avoid a list for zero or one usable yield.

- 2026-12-15: Share async iterator cancellation checks across methods and lambdas. Resolve the token type once per analysis and avoid allocating candidate arrays.

- 2026-12-15: Port the await-for adapter and avoid repeated compilation and cancellation type lookups during async loop lowering.

- 2026-12-15: Reuse iterator and async state machines across rebinding of the same declaration while retaining the current parameter symbols. Keep unrelated methods with matching signatures separate.

- 2026-12-15: Fix iterator lambdas losing outer parameters and reading default values for captured locals across suspension.

- 2026-12-15: Share iterator body construction between methods and lambdas in the C# and Raven sources. Represent the unused synchronous entry point of an awaited iterator with a Boolean false literal.

- 2026-12-15: Preserve out-argument flags and fixed-local information when rewriting iterator storage.

- 2026-12-15: Fixed .NET iterator emission when a catch filter reads a captured parameter after a yield.

- 2026-12-15: Fixed a leak when an iterator exits a loop over a non-generic .NET enumerator that implements IDisposable at runtime. Async and iterator lowering now use the same acquisition and cleanup rules.

- 2026-12-15: Fixed async returns publishing a result before the enclosing finally block disposed a loop enumerator.

- 2026-12-15: Fixed signed 32-bit and 64-bit iterator ranges that wrapped at the integer limits after a yield. Async and iterator lowering now share range advancement and array traversal.

- 2026-12-15: Unified async and iterator loop control in C# and Raven. A retained loop now keeps its own unlabeled transfers while labeled branches can still reach enclosing loops.

- 2026-12-15: Ported iterator local storage to Raven. The visitor reuses the iterator symbol’s field map and preserves existing fields when revisiting a machine.

- 2026-12-15: Ported iterator suspension and completion to Raven. The C# visitor now preserves the original block scope when rewriting iterator bodies.

- 2026-12-15: Ported iterator resume dispatch to Raven. Both implementations reuse integer comparisons per state machine and preserve the original protected region and local scope during resumption.

- 2026-12-15: Ported iterator construction to Raven. Generic iterators now bind their known constructor and captured fields directly without looking them up by name.

- 2026-12-15: Fixed a spurious RAV1503 when both branches of a conditional return explicitly inside a final `match` arm.

- 2026-12-15: Fixed invalid CLI output when the branches of an interface-valued `if` expression produce different concrete implementations.

- 2026-12-15: Fixed incorrect parameter values after `await` and `yield` when parameter names collided with generated state machine fields.

- 2026-12-15: Ported iterator disposal to Raven. Both compilers now share enclosing cleanup frames across suspension points and avoid copying and sorting the active scopes.

- 2026-12-14: Ported .NET async iterator cancellation selection to Raven. Both implementations reuse token equality lookup and avoid temporary collections during enumerator setup.

- 2026-12-13: Ported .NET iterator helper lowering to Raven and removed intermediate collections from fixed-size helper bodies in both implementations.

- 2026-12-13: Binding and lowering now agree on standard iterator signatures. Nested types named `IAsyncEnumerable<T>` or `IAsyncEnumerator<T>` no longer qualify as standard async iterator interfaces.

- 2026-12-13: Port yield-from lowering to Raven and reuse unchanged blocks in both implementations.

- 2026-12-13: Honor declared optional GetAsyncEnumerator arguments during async iteration and preserve unrelated defaults when forwarding cancellation.

- 2026-12-13: Port await-for expansion to Raven, preserve addressable value-type cursors and place a bound extension receiver in its declared slot.

- 2026-12-13: Fix invalid .NET async state machines when the right operand of an eager binary expression awaits. Preserve left-to-right evaluation and short-circuit behavior.

- 2026-12-13: Honor the runtime disposal contract when expanding synchronous loops inside async methods and lambdas.

- 2026-12-13: Port synchronous loop expansion inside async methods to Raven, reuse scoped transfer destinations and retain incomplete iteration records for recovery.

- 2026-12-13: Prevent overloaded inequality from suppressing disposal of non-null resources, including after async suspension.

- 2026-12-13: Port async fault and cancellation handling to Raven and remove temporary collections from hoisted resource cleanup.

- 2026-12-13: Preserve `Task.CompletedTask` as a result in suspended `Task<Task>` methods and use typed defaults for synthetic async completion.

- 2026-12-13: Decline malformed expression tree conversions with repeated parameter symbols and reuse immutable parameter accesses.

- 2026-12-13: Preserve checked integer addition, subtraction and multiplication in .NET expression trees, including nested unchecked expressions.

- 2026-12-13: Port expression tree lowering, share factory resolution and remove unused per-node tracking.

- 2026-12-13: Port numeric constant folding with shared checks for overflow, division and nested checked expressions.

- 2026-12-13: Port block and conditional lowering and reuse unchanged blocks while preserving resource cleanup.

- 2026-12-13: Port lock lowering and diagnose missing or ambiguous runtime lock operations with RAVT008 before emission.

- 2026-12-13: Align the Raven target contracts with the C# defaults for item and keyed collection literals.

- 2026-12-13: Fix spurious RAV0307 errors when a partial base property has a tuple type and its signature is queried before override binding.

- 2026-12-13: Share dictionary traversal between ordinary and async lowering and reuse unchanged dictionary entries.

- 2026-12-12: Port `with` lowering, reuse the value receiver copy and retain binding errors for unresolved convention calls.

- 2026-12-12: Honor the documented `with` convention order for single-member updates. Valid `Update`, `With`, `Clone` and copy constructor calls no longer report a missing member method. Clone assignments require writable instance members.

- 2026-12-12: Preserve outer initializer entries when a constructor argument lowers to a block. Both compiler sources now visit constructor arguments once and share the expression and local initialization path.

- 2026-12-12: Port invocation lowering to Raven and avoid redundant argument array copies in both compiler sources.

- 2026-12-12: Ported portable loop expansion to Raven and prevented invalid static iterator members from reaching receiver conversion. Ordinary .NET iteration is unchanged.

- 2026-12-12: Ported loop control flow to Raven and fixed restoration of outer transfer destinations after interrupted loop visits in both compiler sources.

- 2026-12-12: Ported indexer and tuple field lowering to Raven. Captured indexers now append the final operation directly to the immutable capture sequence in both implementations.

- 2026-12-12: Preserve block scope flags and handle missing expression types during explicit scope-exit cleanup. The default .NET disposal policy is unchanged.

- 2026-12-12: Grouped `use` declarations now dispose earlier resources when a later initializer or cleanup throws on targets with exception unwinding.

- 2026-12-12: Preserved fixed-address and pinned-local information when rewriting propagated declarations. Avoided revisiting unchanged initializers and loading discarded logical `Void` outputs through parentheses.

- 2026-12-12: Ported propagation through calls, branches, patterns and block tails. Grouping parentheses now preserve the same early-return handling as ungrouped arguments. Calls with indexed arguments avoid copying them to search for propagation.

- 2026-12-12: Fixed a lost overflow check when casting a propagated success value inside a `checked` block. An out-of-range value now throws on .NET and a residual still returns before the cast.

- 2026-12-12: Ported the postfix `?` expression rewriter and removed unused exception storage for empty error cases and incompatible exception conversions.

- 2026-12-12: Ported postfix `?` control flow to Raven and removed redundant temporary assignments and exception locals from lowering when a runtime contract bypasses exception capture.

- 2026-12-12: Fixed postfix `?` union propagation so lowering and fallback emission agree on compatible `TryGetValue` overloads and distinguish closed generic payloads.

- 2026-12-12: Fixed union constructor lookup so closed alternatives with different type arguments remain distinct, including after .NET metadata import.

- 2026-12-12: Unified case construction in lowering and CLI fallback emission. Selected unit constructors now receive the omitted unit value. Static constructors are excluded from empty-case lookup.

- 2026-12-12: Ported match statement and expression lowering to Raven. Both implementations now process arms in one pass and avoid a redundant fallback after a final unguarded discard.

- 2026-12-12: Fixed `match` statements and expressions so a failing guard that reassigns the input variable cannot change the value tested by later arms.

- 2026-12-12: Ported pattern rewriting for `is` and match arms to Raven. Both implementations reuse unchanged pattern nodes and share ten new C# test cases.

- 2026-12-12: Fixed calls to imported covariant overrides that incorrectly selected an inherited method with a broader return type when the override accepted nullable references.

- 2026-12-12: Fix type patterns that confused closed union members such as `List<int>` and `List<string>`. Share `TryGetValue` selection across binding and lowering and port it to Raven.

- 2026-12-12: Share union pattern identity across binding, lowering and exhaustiveness analysis, port the matching rules to Raven and avoid temporary collections when lowering constant patterns.

- 2026-12-12: Stop union case searches at the first match or first distinct pair in C# and Raven, preserving diagnostic order without allocating candidate collections.

- 2026-12-12: Port unqualified union case lookup to Raven and preserve ambiguity between distinct cases with missing original definitions in both implementations.

- 2026-12-12: Report invalid nested type declarations in unions without throwing during diagnostic binding.

- 2026-12-12: Ported imported member lookup to Raven and removed intermediate filtering allocations. Empty import scopes now skip candidate collection when falling back to their parent.

- 2026-12-12: Ported lexical type and namespace lookup to Raven. Direct generic imports now match simple names without allocating a metadata-name substring.

- 2026-12-12: Ported extension search dispatch to Raven. Import and namespace binders now share one implementation and defer creating their five caches until a live lookup.

- 2026-12-12: Shared ordered extension candidate aggregation between namespace and import binders and ported it to Raven. Local candidates retain precedence over inherited duplicates.

- 2026-12-12: Fixed a .NET emission failure when different constructions of a generic source type call the same generic method with identical method type arguments.

- 2026-12-12: Ported declaration-aware extension caching to Raven and shared the policy between namespace and import binders. Name-only lookup now allocates its dictionary on first cacheable use.

- 2026-12-12: Fixed non-generic enumeration of synchronous Raven iterators declared on generic classes. On .NET, calling `IEnumerable.GetEnumerator()` could throw `InvalidOperationException`.

- 2026-12-12: Extension classification now uses provider parameter facts without forcing a complete signature. Static lookup excludes members whose classification depends on an unreadable parameter.

- 2026-12-12: Global, import and namespace binders now share lazy extension lookup. The global binder returns the scope iterator directly.

- 2026-12-12: Extension member lookup reuses checked receiver substitutions for the matching method definition and avoids generic inference for non-generic members of non-generic types.

- 2026-12-12: Instance extension properties now use provider parameter facts like methods. Parameter queries report missing signatures as unavailable and preserve zero-parameter signatures.

- 2026-12-12: Extension receiver inference now discards substitutions from rejected candidates, checks array rank and safely handles missing collection type arguments.

- 2026-12-12: Fixed extension lookup through enclosing types with unrelated names or no static extensions. Shared the traversal for methods and properties in both compiler implementations.

- 2026-12-12: Fixed .NET iterator emission for deconstruction and conditional initializers whose pattern locals survive a yield.

- 2026-12-12: Shared extension candidate collection across namespace and import binders. Empty and single-candidate lookups avoid identity construction, and duplicate-only results avoid allocating an array builder.

- 2026-12-12: Ported the receiver-specific extension caches to Raven. Cache-only queries now skip pending entries and cannot substitute a parent result for an unsearched import or namespace.

- 2026-12-12: Ported extension member lookup to Raven. Default results now expose safe empty collections. Partial cache hits ignore failed outputs and reuse distinct immutable arrays.

- 2026-12-12: Fixed .NET emission of class-constrained generic arguments passed to interfaces, including extension receivers.

- 2026-12-12: Named extension lookup now finds members in differently named nested types and recognizes source extension properties. Metadata-only searches no longer hide source results for the same namespace.

- 2026-12-12: Early metadata lookups no longer hide later source declarations or omit source parts of merged namespaces.

- 2026-12-12: Namespace member enumeration now honors cancellation before semantic model lookup and between members generated by one macro.

- 2026-12-12: Reused source symbols now resolve attributes only against a unique matching declaration when several documents share a path. Unmatched documents no longer trigger replacement model creation.

- 2026-12-12: Ported semantic model storage and local macro projection lookup to Raven. Position-based queries now honor registered generated trees before matching source text. Cached source lookups avoid rescanning the source array.

- 2026-12-12: Ported default constructor synthesis to Raven. Parameterized structs and record structs now expose the zero-initializing constructor during signature declaration. Both compilers inspect existing constructors without forcing declaration completion.

- 2026-12-12: Ported compilation-wide source declaration ordering to Raven. The C# host now reuses the semantic model snapshot provided by the concurrent dictionary, avoiding an extra array copy per pass.

- 2026-12-12: Ported synchronous and asynchronous source declaration access to Raven. Both implementations share the same gate checks and release queued requests when declaration completion is published.

- 2026-12-12: Ported source-type classification and array-shape projection to Raven. Both compilers now require an explicit neoCLR async provider before matching source declarations outside source-core classification.

- 2026-12-12: Ported source Object selection and validation to Raven. Both compilers reuse one declaration snapshot and cache neoCLR source-core metadata names per compilation. .NET retains its imported root.

- 2026-12-12: Ported compilation-scoped symbol registration and declaration lookup. Both implementations now annotate missing lookup results as nullable and use one syntax arity calculation.

- 2026-12-12: Ported method body selection for records, auto-properties, deconstruction and unions. The dispatcher takes its clone name from the target contract.

- 2026-12-12: Ported union and case `ToString()` synthesis to Raven, shared case formatting across both paths and removed unused reflection-based display generation.

- 2026-12-12: Ported union payload formatting and reflection-free display synthesis to Raven. C# and Raven check nullable runtime signatures when selecting string operations.

- 2026-12-12: Fixed invalid CLI exception filter stack usage for typed and untyped guarded catches.

- 2026-12-12: C# and Raven PE assembly symbols now retain the shared lazy metadata index, avoiding a weak-table lookup on each access.

- 2026-12-12: Fixed false RAV2204 diagnostics when an ordinary nested function captures parameters or locals of its enclosing static function expression. The semantic model now attributes these captures to the nested function.

- 2026-12-12: Port union Value, HasValue and TryGetValue synthesis, sharing the nullable payload guard and preserving output initialization on every failure path.

- 2026-12-12: Port union construction, case backing fields and tag selection. Use the containing union’s payload position for a case originating in another union.

- 2026-12-12: Fix record ToString emission when user-defined generic or by-reference PrintMembers overloads coexist with the generated method.

- 2026-12-12: Port record ToString and PrintMembers, reusing the matching StringBuilder.Append(object) overload within each body.

- 2026-12-12: Port typed, boxed and virtual record equality. Resolve the comparer definition once per body and select the by-value object overload.

- 2026-12-12: Preserve synthesized value and by-reference overloads of the same parameter type in both compiler symbol tables.

- 2026-12-12: Port record equality operators and bind generated inequality to the matching equality signature even when other overloads exist.

- 2026-12-12: Port record hashing to Raven, select the matching .NET hash overloads and mark synthesized body temporaries as implicit.

- 2026-12-12: Port record cloning and copying. Reuse declared storage for source records, preserve generic field substitution and terminate inherited deconstruction lookup on invalid cycles.

- 2026-12-12: Fix missing union deconstruction assignments after by-reference inputs and keep record outputs aligned when a getter is absent. Port both body generators and automatic accessors to Raven.

- 2026-12-12: Port synthesized member lookup and property access. Generated calls now check receiver kind, generic arity and parameter passing mode before selecting a runtime overload.

- 2026-12-12: Port synthesized method body caching to Raven. Single-body queries now reject combined views and consistently lower the first published original.

- 2026-12-12: Port entry-point selection to Raven and limit buffering to Main methods in both compilers.

- 2026-12-12: Fix duplicate state-machine emission entries after method rebinding and retain iterator machines for distinct captured receiver types in the C# and Raven implementations.

- 2026-12-12: Port synthesized delegate reuse to Raven and collect method-reference parameter types and reference modes in one pass.

- 2026-12-12: Port array, pointer, generic, intersection, union, tuple and function construction to Raven. Fix first-use unit initialization and parameterless Action metadata fallback.

- 2026-12-12: Fix duplicate source namespace entries and port indexed namespace creation and function discovery to Raven.

- 2026-12-12: Port namespace caching, member promotion and synthesized container reuse to Raven. Move native namespace member identity into the target contract.

- 2026-12-12: Fix duplicate System namespace and Unit entries in source member enumeration. Port unit owner selection and namespace construction to Raven.

- 2026-12-12: Port top-level program selection to Raven and avoid copying global statements when no declaration-only macro needs filtering.

- 2026-12-12: Port per-tree Program, Main and MainAsync synthesis. Reuse source locations and references across synthesized entry-point symbols.

- 2026-12-12: Port namespace member discovery and reuse a single namespace enumeration for unfiltered queries in both implementations.

- 2026-12-12: Infer method type arguments from constructed containing types in C# and Raven, including ImmutableArray<T>.Builder inside dictionaries.

- 2026-12-12: Port the source declaration index and build ordered declaration groups without repeatedly copying immutable arrays.

- 2026-12-12: Initialize the .NET constructor receiver before copying it into a body closure. This fixes invalid IL when local functions capture instance state.

- 2026-12-12: Preserve line breaks after formatted statements in both normalizers, including freestanding macro expansions.

- 2026-12-12: Port file scope classification and function body searches. Reuse syntax-only results for top-level statements and Main discovery.

- 2026-12-12: Port lazy declaration table publication and share completed per-tree declaration maps across compatible snapshots in both implementations.

- 2026-12-12: Preserve earlier explicit macro references across chained Compilation.AddMacroReferences calls and port plugin discovery to Raven.

- 2026-12-12: Port Compilation.AddSyntaxTreesWithLocalMacros and avoid repeated plugin checks, unnecessary declaration copies and helper searches in macro-free files in both compilers.

- 2026-12-12: Resolve constructor calls in static methods when a same-named instance property or field of that type has no receiver. Local and parameter shadowing is preserved.

- 2026-12-12: Port regular and script compilation input construction, annotate nullable assembly names and centralize the existing reference fallback in both implementations.

- 2026-12-12: Port EditorConfigDiagnosticOptions and share configuration discovery and matching for files in the same directory during each load.

- 2026-12-12: Port RavenFileExtensions and avoid allocating extension substrings and capturing predicates in both implementations.

- 2026-12-12: Port analyzer selection and share name matching between enable and disable checks in both implementations.

- 2026-12-12: Port CompilationWithAnalyzersOptions with shared constructor, immutable copy and .NET metadata contracts.

- 2026-12-12: Preserve increment and decrement results used as array indices in .NET statement assignments. This fixes invalid IL in the ported parser when merging lambda parameter attributes.

- 2026-12-12: Keep a grouped name before a line break or closing brace from consuming the following statement as a cast operand.

- 2026-12-12: Port RavenPrelude and OptionalFacts to Raven and share their constant and syntax contracts with C#.

- 2026-12-12: Fold concatenated and interpolated constant strings in the shared binder, preserving runtime calls for nonconstant operands.

- 2026-12-12: Port the .NET script submission runtime with nested execution scopes, typed slots and nullable results.

- 2026-12-12: Port script options and runtime reference discovery to Raven and avoid constructing duplicate file references.

- 2026-12-12: Port .NET target framework resolution to Raven, include user installations and skip repeated roots and unrelated folders during discovery.

- 2026-12-12: Port .NET reference pack discovery and avoid regenerating version patterns for every directory.

- 2026-12-12: Initialize struct storage directly in .NET constructors and synthesized record struct copies.

- 2026-12-12: Prefer matching delegate input types when inferring generic results from overloaded methods such as Path.GetFileName.

- 2026-12-12: Port the code generation debug switches and conditional logging overloads to Raven.

- 2026-12-12: Port declaration lookup to Raven and remove captured predicates in both compilers.

- 2026-12-12: Document neoCLR's 12,288 selected function capacity and matching
  native root probe. The 8,192 generic clone limit, Raven compiler behavior and
  Runtime Contract settings remain unchanged.

- 2026-12-10: Document neoCLR bounded shared descriptor groups and open descriptor
  prefixes, with independent 2,200-shape and 700-definition regressions. Eight
  reflection-query controls pass without changes to Raven compiler source or
  Runtime Contract settings.

- 2026-12-10: Document neoCLR native result-mapping graph capacity: 4,096 closed
  types with matching collector validation and focused boundary tests. Raven
  compiler source and Runtime Contract settings remain unchanged.

- 2026-12-10: Document neoCLR's native dynamic-function result boxing correction
  and completed selection/GC-layout controls. No compiler or Runtime Contract change.

- 2026-12-10: Document neoCLR's native generic-boxing conformance fix: retain
  interface views through specialization, then prune unboxed values by reachability.
  Stable compiler source and Runtime Contract settings remain unchanged.

- 2026-12-10: Document neoCLR TaskCompletion as ordinary managed interface dispatch;
  generated await behavior, custom awaiters and Runtime Contract settings are unchanged.

- 2026-12-10: Document neoCLR's corrected nominal-bound import for generic value
  owners, qualified independently with CLR and native metadata controls. No Raven
  compiler source, Runtime Contract configuration or default-target change.

- 2026-12-10: Document neoCLR native initialized value-record arrays as an
  independently qualified backend correction. Standard newarr and Runtime Contract
  configuration are unchanged; stable Raven main needs no compiler source changes.

- 2026-12-10: Port decimal value-contract rewriting to Raven and share its existing operator-services boundary with C#, preserving target-selected metadata contracts and exact decimal representation.

- 2026-12-10: Preserve null-valued block results across cleanup without widening their CLI stack type to object, keeping string/interface returns verifiable and resource effects ordered.

- 2026-12-10: Preserve the declared interface result type when emitting reference null-coalescing expressions, keeping single evaluation, lazy fallback and verifiable CLI stack joins.

- 2026-12-10: Port the .NET Reflection.Emit type/callable adapters and capability profile to Raven, preserving shared emission contracts and target-owned backend handles.

- 2026-12-10: Stop emitting result bookkeeping after abrupt block expressions. Preserve return/throw cleanup and valid persisted stack bounds for subsequent calls.

- 2026-12-10: Use value-copy semantics for struct `with` expressions, including imported Raven and C# record structs. Preserve the original value, evaluate the receiver once, skip user copy constructors, and require writable instance members. Reference-type copy conventions remain separate. Preserve imported init-only setter signature modifiers so cross-assembly updates resolve at runtime.

- 2026-12-10: Avoid the redundant final lexical type lookup when collecting overloads for an already identified method group. Preserve ordinary symbol lookup and all method-candidate ordering.

- 2026-12-10: Fix cold semantic queries selecting a same-named type's constructor instead of a containing or inherited method. Preserve lazy source-declaration behavior while deferring lexical overload resolution to contextual binding.

- 2026-12-10: Preserve defensive match fallbacks for unnamed enum values, including nullable and nested enum domains. Redundant-fallback diagnostics now consider runtime coverage by preceding arms, while declared-member exhaustiveness remains unchanged. Apply the coverage distinction in both C# and Raven implementations.

- 2026-12-10: Port framework identity/version records to Raven with shared C# contracts. Fix compact .NET Framework monikers, whole-input parsing, unversioned platform suffixes, legacy netcoreapp formatting, revision preservation and recursive fallback formatting in both implementations.

- 2026-12-10: Resolve method calls through a simple receiver sharing its type name using both static and instance candidates. Evaluate a value receiver only when an instance overload is selected, preserving nullable, accessibility and static-context diagnostics.

- 2026-12-10: Parse predefined-type member expressions after match-arm arrows in both compiler implementations. Preserve following-arm recovery and the same behavior in keyword-first and postfix match forms.

- 2026-12-10: Document neoCLR main's integrated managed-reference-local metadata
  dependency, including current extended CLI persistence/loading. Paired main and
  bootstrap compiler consumers pass interpretation in both formats; main's
  existing control also passes JIT. Bootstrap reference locals remain a JIT gap;
  broader record emission and native bootstrap qualification remain open. No
  Raven compiler source/default change or modification to the active port worktree.

- 2026-12-03: Preserve optional-parameter defaults across diagnostic and semantic queries. Give default expressions their own binder and declared target type, preventing valid constructor defaults from becoming cached errors and losing optional metadata during later signature completion. Cover class/record constructors and union cases; target admission policies are unchanged.

- 2026-12-03: Port callable declaration admission, override classification and backend builder contracts to Raven, preserving target capability checks. Keep the unchanged C# body-lowering adapter separate pending its port.

- 2026-12-03: Route record-clone declaration admission through source-container services in preparation for the callable-plan port, preserving the target Runtime Contract and removing a concrete Compilation dependency.

- 2026-12-03: Port complete union declaration discovery to Raven, preserving physical case ownership, uncalled methods/accessors, deduplication and immutable member snapshots before target admission.

- 2026-12-03: Port portable emission capabilities, callable signatures and source type/interface admission plans to Raven. Preserve target-owned admission and explicitly annotate nullable signature failure outputs in both compiler sources.

- 2026-12-03: Admit explicit unchecked conversions between pointers and integer types, including native integers. Preserve implicit rejection and portable target capability checks; checked pointer lowering remains unsupported.

- 2026-12-03: Support all six pointer-to-pointer comparisons in shared C#/Raven operator binding. Compare unsigned native addresses in .NET emission and retain explicit portable-target capability checks, including for different pointer element types.

- 2026-12-03: Port the logical linear-emission value contracts to Raven, preserving record equality, readonly metadata, source locations and compiler-symbol identity while keeping physical backend handles separate.

- 2026-12-03: Port primitive emission signatures and compiler-symbol handle lookup to Raven, retaining backend-owned physical handles. Explicitly annotate failed signature creation as nullable in both implementations.

- 2026-12-03: Correct primary-constructor parameter/member precedence: instance initializers see parameters, explicit members win in member bodies, and constants or macro-generated members no longer acquire competing capture storage. Preserve cold partial-file semantic-query behavior and invalidate primary-constructor syntax caches in both compiler sources when declarations are added.

- 2026-12-03: Port emission value/context models to Raven. Give EmitInfo explicit typed equality and operators in both sources while preserving its existing field comparison; retain EmitContext record-copy behavior and static field metadata.

- 2026-12-03: Correct syntax boundary-token navigation in both compiler sources: skip absent optional tokens, use token width for zero-width filtering, and preserve leading/trailing trivia access and replacement. This restores macro documentation on declarations using ordinary bracket attributes.

- 2026-12-03: Port the opt-in async cancellation protocol helper to Raven, preserving unique eligible-member lookup and removing its temporary candidate array in both implementations. .NET cancellation-propagation defaults are unchanged.

- 2026-12-03: Keep `let ... else` captures out of the failed-match branch while preserving enclosing field lookup; reuse cached local/parameter symbols before contextual argument lookup, retaining declaration identity across query orderings.

- 2026-12-03: Port IL-builder contracts and the reflection emission adapter to Raven. Reject labels/locals owned by another builder and make remaining-label finalization idempotent in both compiler sources.

- 2026-12-03: Port field-initialization planning to Raven and pass the target-owned unit symbol explicitly from .NET, portable and neoCLR callers; preserve initializer order, storage/parameter filtering and constructor delegation through shared contracts.

- 2026-12-03: Port the projected delegate reflection adapter to Raven, preserving definition identity, reflection metadata and non-invocable emission wrappers; share constructor/invoke projection contracts with the C# bootstrap.

- 2026-12-03: Port assembly-reference normalization to Raven with shared C# metadata contracts for scope retargeting, identity/token preservation, proxy replacement, signature wrappers and portable symbols. Preserve the C# bootstrap implementation and annotate intentional Cecil null assignments in both sources.

- 2026-12-03: Copy lone array spreads instead of reusing their source storage for array and enumerable collection targets; preserve single evaluation and independent subsequent mutations.

- 2026-12-03: **Breaking:** remove the special `![...]` collection syntax and its `CollectionExpressionSyntax.ExclamationToken`, `IsMutableByDefault` and `IsImmutableByDefault` API. Untargeted .NET literals now infer mutable `List<T>`/`Dictionary<K,V>`; explicit collection targets retain contextual behavior. neoCLR defaults are owned by its List/Map target contracts, with native construction gaps documented.

- 2026-12-03: Bind array property patterns through ordinary member lookup, including inferred nullable-array receivers. Preserve null/type checks and successful captures; portable array-length patterns require the target array-length capability.

- 2026-12-03: Apply implicit constant conversions to targeted collection elements, accepting in-range integer constants for byte arrays and other collection targets while retaining range checks and rejecting nonconstant or spread-element narrowing.

- 2026-12-03: Recover missing invocation arguments during generic pre-inference, reporting malformed callback syntax as diagnostics instead of crashing analysis or emission.

- 2026-12-03: Port metadata parameter identity, generic-slot and method-proxy helpers to Raven; extract their C# counterparts from the emitter and share value/metadata contracts across implementations.

- 2026-12-03: Preserve resolved runtime type scopes during CLI metadata normalization even when the input has no `System.Private.CoreLib` reference. Unchanged images retain the byte-copy fast path.

- 2026-12-03: Match persisted method generic parameters by their slot kind even before `DeclaringMethod` is available, preserving constructed imported owners and preventing invalid generic call references in ordinary .NET emission.

- 2026-12-03: Retain value-producing expression-block statements in their original binding context, preserving local symbol identity and emitted behavior after operation queries and analyzer traversal.

- 2026-12-03: Complete source constants on their canonical field symbols after forward references resolve, preserving literal metadata, inferred types and runtime values across declaration and analyzer query ordering.

- 2026-12-03: Recover nested type binders using their own declaration symbols, preserving method overrides and runtime dispatch after incremental operation queries.

- 2026-12-03: Preserve contextually bound lambda bodies during capture queries. Treat empty capture sets as valid, preventing capture inspection and unused-local analysis from corrupting sibling getters before emission.

- 2026-12-03: Run one-shot compiler diagnostics and analyzers against the emitting compilation, avoiding duplicate generator execution and full diagnostic binding while preserving workspace analysis isolation and emission validation.

- 2026-12-03: Clear inactive semantic-query and declaration-access depth entries from the execution context, preventing per-query allocation growth as more documents and compilations are visited. Preserve nested scopes and async gate ownership.

- 2026-12-03: Reuse cached invocation symbols before reconstructing available candidates in semantic queries, retaining pipeline handling and provisional callback recovery.

- 2026-12-03: Preserve local and parameter precedence over imported enum constants in target-typed expressions. Keep bound operations and emitted values consistent with lexical symbol lookup for .NET and neoCLR shared binding.

- 2026-12-03: Index syntax type declarations once per compilation snapshot for available-symbol lookup, avoiding repeated whole-tree scans for distinct names while preserving lazy binding, declaration order, arity and snapshot isolation.

- 2026-12-03: Avoid closure and iterator allocations in PE assembly metadata-name lookup in both compiler sources, preserving module order, replacement and first-type selection.

- 2026-12-03: Cache complete PE namespace-container classifications in both compiler sources. Preserve independent language/runtime marker rules, positive short-circuiting and retries for incomplete attribute metadata while avoiding repeated reflection reads and allocations.

- 2026-12-03: Dispose ordinary .NET synchronous `for` enumerators on completion, loop exits and exceptions. Preserve acquisition failure behavior, avoid boxing value-type enumerators, and check runtime disposability for unsealed reference enumerators. Keep selected no-exception runtime cleanup under its existing target policy.

- 2026-12-03: Avoid candidate collection allocations for missing and unique source-namespace type lookups in both compiler implementations. Preserve locking, later member registrations, duplicate handling, source preference and generic arity selection.

- 2026-12-03: Keep syntax-node spans and exterior trivia consistent with missing boundary tokens in both compiler implementations. Prevent spans from extending beyond full spans, retain trivia on missing tokens, and compute spans from green-tree widths without allocating red children.

- 2026-12-03: Classify namespace member containers before duplicate suppression, avoiding recursive symbol hashing for ordinary types and allocating the duplicate set only when needed. Preserve synthesized-container precedence and promoted-member lookup.

- 2026-12-03: Defer property and indexer arrow bodies during member-signature declaration. Retain their executable binders for later semantic queries, diagnostics and emission, avoiding premature body binding and declaration re-entry. Recover deferred accessor owners for classes, records, unions and extensions, including `init` and overloaded indexers, through the shared binder.

- 2026-12-03: Index global import syntax once per compilation snapshot instead of rescanning every source tree during namespace and compilation-unit binding. Preserve directive order, duplicate locations, ordinal redundancy checks and fresh imports after source changes; macro-only trees remain outside the consumer import scope.

- 2026-12-03: Acquire semantic access for document diagnostics before collecting diagnostics or invalidating macro state, preventing inverted declaration/diagnostic lock ordering with concurrent symbol queries. Honor cancellation for cached document diagnostics as for ordinary semantic queries.

- 2026-12-03: Collect type-resolution scopes once per query, avoiding repeated global-root enumeration and intermediate import lists while preserving import precedence, namespace identity and declaration-state freshness. Keep reference-assembly iteration strongly typed to avoid boxing. Shared compiler behavior and the default .NET target are unchanged.

- 2026-12-02: Implement `IEquatable<SyntaxList<TNode>>` and use typed nullable equality in both compiler sources, preserving list identity and null behavior without boxing each comparison. Compute source namespace metadata names once, and extend inherited binder lookup scopes only when needed without mutating parent scopes or caching across semantic states.

- 2026-12-02: Keep ordinary type-name formatting from querying union classification and binding source attributes unnecessarily. Union member expansion still applies when requested for a union symbol; the correction is shared by the C# and Raven implementations.

- 2026-12-02: Compute imported namespace metadata names once per symbol in both compiler sources, preserving namespace identity and lazy member loading while avoiding repeated ancestry walks and allocations during binding.

- 2026-12-02: Resolve visible local and parameter argument symbols before contextual method-group lookup in `GetSymbolInfo`, avoiding repeated imported-function searches and unrelated declaration completion during analyzer and editor queries. Contextual method-group binding remains the fallback when no visible value is available.

- 2026-12-02: Supply the Raven compiler port's missing `ClosedHierarchyAttribute` counterpart, preserving the C# constructor, permitted-type array and class/interface metadata contract. neoCLR uses the contract for both hierarchy kinds; .NET native closed-interface support is not implied.

- 2026-12-02: Clarify that the Raven source port primarily covers the Raven.CodeAnalysis compiler library. Defer language-server and surrounding-project translation while allowing supporting fixes there; retain NeoCLR consistency work and .NET defaults.

- 2026-12-02: Reconcile main's extended-metadata and compiler fixes with the Raven port's renamed symbol API and target-service architecture. Mirror character-provider normalization in Raven and retain .NET defaults. Continue encountered neoCLR metadata gaps within porting/parity stabilization; merge the port back into main after the complete port and validation gates.

- 2026-12-02: Record scoped generic ancestry qualification in neoCLR: 319 metadata/generic/variance/inheritance tests pass and the fixture matches CLR behavior. Production consumers now reach a cycle/depth rejection; integration remains incomplete pending reconciliation. No Raven compiler source or default change.

- 2026-12-02: Make main-to-port reconciliation a prerequisite for further porting, semantic fixes and general stabilization. Preserve the existing port worktree and validate paired-source parity before continuing.

- 2026-12-02: Record neoCLR imported scalar receiver-storage qualification and the shared .NET metadata/IL direction. Scalar calls pass both engines and nominal metadata tests; production generic consumers advance to an imported-interface ancestry gap. No Raven compiler source or default change.

- 2026-12-02: Supply finality in neoCLR symbol-authored method references, permitting generic final interface implementations without discarding virtual dispatch. Add concrete/constructed/interface import-emission regressions; CLR metadata controls pass, while native MethodSpec/type loading and full Logging generic-signature encoding remain integration gaps. Rebuild the adapter with the matching metadata SDK; .NET and defaults are unchanged.

- 2026-12-02: Admit imported final virtual methods through the neoCLR symbol-only callable contract. HashMap.Find emits and its provider/consumer returns 42 in interpreter and JIT. Configuration, DependencyInjection and Options compile; Logging still exposes generic class-slot encoding limits. Complete metadata integration before resuming the ordinary porting procedure; .NET and output-format defaults are unchanged.

- 2026-12-02: Import native method finality through the supported metadata view, preserving final interface implementations and constructed generic/accessor flags. Imported Count executes in interpreter and JIT; DependencyInjection compiles, while three full libraries retain callable-admission gaps. Treat porting and metadata integration as one bootstrapping effort, with porting primary. .NET and format defaults remain unchanged.

- 2026-12-02: Record Raven qualification of distinct imported explicit-property slots across constructed interfaces, with both neoCLR formats/engines and .NET controls. No compiler-source change.

- 2026-12-02: Document extended CLI imported explicit-interface mappings and Raven provider/consumer qualification, including inherited generic conformance. No compiler-source, Runtime Contract or format-default change.

- 2026-12-02: Record the imported explicit-interface MethodImpl persistence gap with a Raven provider/consumer audit. Native execution passes both neoCLR engines; extended writing remains unsupported. No compiler-source or Runtime Contract change.

- 2026-12-02: Document extended neoCLR persistence of scoped nominal intersection arguments, with generic fields/forwarders and API-authored casts retaining separate owner/method scopes. No compiler source or Runtime Contract changes.

- 2026-12-02: Record regression qualification of existing reader-backed ReturnType<T> namespace-function imports and retained func constraints. No compiler or metadata implementation changes.

- 2026-12-02: Document neoCLR ReturnType<T> field persistence and imported owner substitution, retaining function constraints and the .NET target boundary. No compiler source or Runtime Contract changes.

- 2026-12-02: Document neoCLR pointer field-reference admission, retaining existing unsafe mode, pointer semantics and generic scope checks. No compiler source or Runtime Contract changes.

- 2026-12-02: Document neoCLR generic namespace-function imports with intersection parameters/results, preserving the .NET target exclusion and existing scope checks. No compiler source or Runtime Contract changes.

- 2026-12-02: Document neoCLR intersection-field persistence and import qualification, preserving the .NET target exclusion and existing reference-bound semantics.

- 2026-12-02: Document neoCLR generic union-field substitution in local/imported metadata references and matching runtime owner-scope validation, with no compiler source, Runtime Contract or format-default changes.

- 2026-12-02: Document neoCLR union-field persistence and cross-assembly storage qualification without compiler, Runtime Contract or format-default changes.

- 2026-12-02: Document neoCLR callable field-reference admission, preserving generic substitution, scope validation and existing callback semantics without compiler or Runtime Contract changes.

- 2026-12-02: Document neoCLR closed tuple field persistence and imports, qualified with Raven copy/replacement consumers in both engines and a .NET control. No compiler source, Runtime Contract or default-format changes.

- 2026-12-02: Document neoCLR nested nominal field signatures and cross-assembly nested-struct storage, preserving declaring-chain identity and runtime semantics without compiler or Runtime Contract changes.

- 2026-12-02: Document neoCLR nominal value field-reference admission, including generic struct storage and owner substitution. Preserve CLI value encoding and runtime semantics without compiler or Runtime Contract changes.

- 2026-11-27: Document neoCLR nested nominal function-reference admission and nested-struct import qualification. Preserve declaring-chain identity; keep the nested generic class source-admission gap separate. No compiler source or Runtime Contract changes.

- 2026-11-27: Document neoCLR authored jagged-array field references with generic owner substitution and preserved CLI array semantics; no compiler source or Runtime Contract changes.

- 2026-11-27: Document neoCLR authored method-reference support for jagged generic arrays, retaining CLI array semantics and nested scope/ownership checks without compiler or Runtime Contract changes.

- 2026-11-27: Document neoCLR metadata support for closed tuples across generic free-function imports and authored references. Existing source and Runtime Contracts are preserved; open tuple elements remain outside this qualification.

- 2026-11-27: Correct the generic union-import gap attribution: neoCLR authored-function metadata admission omitted unions. Its facade fix supports the unchanged Raven cross-assembly consumer in both formats without compiler or Runtime Contract changes.

- 2026-11-27: Document external neoCLR scoped nominal-union persistence: local generic consumers pass both formats/engines and .NET; generic imported-function admission still fails in both neoCLR formats. No compiler source or Runtime Contract changes.

- 2026-11-27: Qualify local and cross-assembly struct unions with neoCLR extended nominal-value signatures and ancestry binding. Both formats/engines and the local .NET control pass; enum signature snapshots remain distinct from runtime qualification. Compiler source, Runtime Contracts and defaults are unchanged.

- 2026-11-27: Qualify generic function alternatives inside neoCLR union signatures and body TypeSpecs. Method/type-generic Raven consumers and authored generic locals/casts pass both formats/engines, with a matching .NET source control and invalid-scope rejection. Compiler source, Runtime Contracts and defaults are unchanged.

- 2026-11-27: Qualify all 14 primitive/String union round-trips in Native/ExtendedCli on both neoCLR engines, including primitive pattern/extraction persistence and exact backend identity. Record the full .NET control's Test_nint BadImageFormatException and passing subset separately; no compiler source, Runtime Contract or output-default changes.

- 2026-11-27: Qualify existing callback-to-union widening and function-pattern invocation with neoCLR extended TypeSpec persistence in both engines and .NET. Record closed-function profile limits and destination-typed null lowering; compiler source, Runtime Contracts and output defaults are unchanged.

- 2026-11-27: Record neoCLR native callable identity/value-equality qualification and Raven Object.ReferenceEquals controls on both formats/engines and .NET. Direct callable `!=` remains a documented neoCLR compiler-admission gap; no compiler source or default-output change.

- 2026-11-27: Qualify existing Object-to-function pattern binding against neoCLR's extended cast/test persistence in both engines and .NET. Preserve callable matching and null behavior; record the separate native callable identity gap. Compiler source, Runtime Contracts and output defaults remain unchanged.

- 2026-11-27: Qualify existing Raven reference-union widening with neoCLR's extended castclass/isinst TypeSpec persistence in both engines. Record separate source-admission gaps for union-to-intersection casts and constructed/open method bounds. Compiler behavior, Runtime Contracts and format defaults are unchanged.

- 2026-11-27: Record mixed structural-bound source/import gaps: RAV0364 for an intersection containing a union, RAV0103 for the opposite source formula, and IntersectionTypeSymbol rejection during metadata import. neoCLR API-authored native/extended execution is qualified separately; compiler behavior and defaults unchanged.

- 2026-11-27: Qualify closed constructed reference constituents in extended CLI structural constraints using local/importing/forwarding Raven consumers in both neoCLR engines and a .NET local control. Preserve RAV0320 for incomplete intersections; compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Qualify imported structural constraint declarations and generic forwarding through extended CLI in both neoCLR engines, retaining RAV0320 for unsatisfied imported intersections. Document matching metadata bridge requirements; compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Document extended CLI persistence of existing closed local reference union/intersection method constraints and both-engine qualification with the matching neoCLR metadata bridge. No compiler source, Runtime Contract or format-default change; imported/constructed structural constraints remain unqualified.

- 2026-11-27: Qualify importing and calling an extended CLI method with class/interface bounds in both neoCLR engines. Retain the source-conjunction structural constraint rejection separately; compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Qualify imported class/interface method bounds through extended CLI using a two-assembly Raven consumer in both engines. Document standard TypeRef constraint persistence and provider validation; compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Record a fresh complete-library checkpoint after neoCLR operation persistence: Configuration, DI, Logging and Options remain blocked by compiler admission. Preserve integration ownership and existing flags; no compiler-source or output-default change.

- 2026-11-27: Qualify unsafe pointer-cast source on .NET and both neoCLR engines, including nonzero-address library controls. Document extended conv.u/typed-local persistence and native backend support; compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Qualify the same tuple-assignment/copy consumer on .NET and both neoCLR engines; document extended structural tuple-store persistence. Compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Qualify generic constrained interface calls on value and reference receivers in extended CLI and both neoCLR engines. Document standard prefix persistence with existing Self semantics; compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Document extended CLI checked conversion persistence, direct Raven casts and terminal overflow in both engines. Record double-to-native-integer source rejection separately; compiler source, Runtime Contracts and format defaults unchanged.

- 2026-11-27: Document checked arithmetic in extended CLI with direct Raven success/overflow execution in both engines. Record full-core nint/nuint operator admission failures separately; compiler source, Runtime Contracts and defaults unchanged.

- 2026-11-27: Record direct Raven checked-add execution in both neoCLR engines with native output and extended writer rejection at add.checked. Track the persistence gap independently of compiler admission failures; compiler source and defaults unchanged.

- 2026-11-27: Document neoCLR static interface property accessor persistence and direct Raven provider/consumer execution in both engines. Compiler source, Runtime Contracts and format defaults unchanged.

- 2026-11-27: Record passing neoCLR generic-interface helper metadata/runtime controls and a direct Raven provider rejected in both Native and ExtendedCli. Identify generic-owner static-body admission checks for later compiler integration; no compiler source change.

- 2026-11-27: Document extended CLI static interface helper persistence/imports and direct Raven execution in both neoCLR engines. Compiler source, Runtime Contracts and format defaults unchanged.

- 2026-11-27: Record neoCLR metadata definition imports for generic abstract-class slots, with API-authored and direct Raven execution in both engines. Compiler source, Runtime Contracts and format defaults unchanged.

- 2026-11-27: Record direct neoCLR inherited generic-interface execution in both engines and fresh Configuration/DI/Logging/Options compiler-admission failures. Runtime qualification does not close the full-library gate; compiler source and defaults unchanged.

- 2026-11-27: Document neoCLR imported constructed class-base persistence and direct Raven generic inheritance/override execution in both engines. Compiler source, Runtime Contracts and format defaults unchanged.

- 2026-11-27: Document neoCLR local constructed base persistence and direct Raven generic inheritance execution in both engines. Compiler source, Runtime Contracts and format defaults unchanged; constructed external ancestry remains open.

- 2026-11-27: Document neoCLR abstract-class slot import/persistence and corrected class/interface classification. Direct Raven abstract-base override dispatch passes both engines; compiler source, Runtime Contracts and output defaults unchanged.

- 2026-11-27: Document extended CLI imported nongeneric inheritance support and direct Raven base-constructor/storage/override qualification in both engines. Compiler source, Runtime Contracts and output defaults remain unchanged.

- 2026-11-27: Record the external class-base persistence gap: identical Raven inheritance code passes Native execution in both engines but ExtendedCli writer admission rejects it. Compiler behavior and output defaults remain unchanged.

- 2026-11-27: Qualify a direct neoCLR full-core array consumer with initialized allocation, bound callbacks and iterator execution in both engines; compiler source and output defaults unchanged.

- 2026-11-27: Document neoCLR metadata native-stack authoring normalization and both-engine Raven nuint call/return qualification. Declared storage signatures, compiler source, Runtime Contracts and output defaults remain unchanged.

- 2026-11-27: Document neoCLR native-sized newarr length support and a both-engine Raven-provider harness. Public Array.Create signature, compiler source, Runtime Contracts and format defaults remain unchanged.

- 2026-11-27: Document neoCLR array fault-order correction and both-engine Raven null/negative-index checks. No compiler source, Runtime Contract or output-format changes.

- 2026-11-27: Document neoCLR literal-null compact reference-array fix and both-engine Raven fault preservation. No compiler source, Runtime Contract, literal identity or writer-default changes.

- 2026-11-27: Correct neoCLR String-scope audit diagnosis using isolated .NET/both-engine controls: compact literal-null array reads are the failing scope consumer. Existing literal identity and compiler behavior remain unchanged.

- 2026-11-27: Document neoCLR native-sized array index support and direct Raven nint-index NEOMETA001 gap. A Raven-provider harness passes both engines; compiler source, Runtime Contracts and format defaults are unchanged.

- 2026-11-27: Document neoCLR compact Boolean-array support and both-engine qualification of a normalized Raven bool-array sample. No compiler source, Runtime Contract or writer-default changes.

- 2026-11-27: Document compact reference-array support in neoCLR and both-engine execution of a normalized Raven string-array sample. Compiler source, Runtime Contracts and writer defaults remain unchanged; covariance remains an alignment gap.

- 2026-11-27: Document compact native-integer/U4 array reader support and both-engine execution of a normalized Raven nint-array probe. No compiler source, Runtime Contract or writer-default changes.

- 2026-11-27: Document compact narrow integer array support in neoCLR and both-engine execution of a normalized Raven byte-array program. Compiler source, Runtime Contracts and writer defaults remain unchanged.

- 2026-11-27: Document compact I8/R4/R8 array reader support in neoCLR and both-engine execution of a normalized Raven Double-array program. No compiler source, Runtime Contract or writer-default changes.

- 2026-11-27: Qualify compact I4 array instruction compatibility in neoCLR using a controlled rewrite of Raven-emitted typed array operations. Both engines execute the normalized source program; compiler source and writer defaults remain unchanged.

- 2026-11-27: Document extended CLI ldelema/runtime support and the remaining Raven ref-array-element emission gap. A metadata-authored array caller invokes a Raven ref function in both engines; the direct source consumer remains rejected. No compiler source or Runtime Contract changes.

- 2026-11-27: Qualify full-core Array<StringComparison> initialized reads and typed writes in both neoCLR engines. No compiler source, Runtime Contract or metadata encoding changes.

- 2026-11-27: Document imported Int32 enum boxing and pattern qualification against the extended metadata writer; preserve existing exact enum-unboxing semantics and record the .NET cross-enum difference. No compiler source or Runtime Contract change.

- 2026-11-27: Qualify full-core imported enum default/ref/copy flows in both neoCLR engines after runtime storage admission. No compiler source, Runtime Contract or encoding changes.

- 2026-11-27: Qualify imported Int32 enum conversions against the extended core in both neoCLR engines after writer/stack-lowering support. Preserve named and undefined values; no compiler source or Runtime Contract changes.

- 2026-11-27: Record rebuilt-driver implementation-library failures and imported enum conversion audit: unchanged Raven Native control runs in both engines, while ExtendedCli reaches the local-enum-only writer guard. No compiler source changes.

- 2026-11-27: Record the new neoCLR CreateMethodReference.isInitOnly contract and successful driver rebuild. Symbol-authored imports and Raven-provider harnesses pass both engines. The emitter must still pass its InitOnly semantic fact; no compiler source changes in this slice.

- 2026-11-27: Record neoCLR imported init-setter admission and strict provider agreement. Raven provider bodies pass both engines through a faithful metadata import; the existing symbol-only consumer now rejects its omitted modifier. Track CreateMethodReference init-only propagation for integration; no compiler source change.

- 2026-11-27: Record imported init-only setter emission discrepancy: consumer MemberRef omits IsExternalInit modreq retained by the provider. Both neoCLR execution paths pass only without the marker; correctly authored metadata exposes a runtime reader gap. No compiler changes in this audit.

- 2026-11-27: Qualify zero/two-argument dependent callbacks and complete SignalsDemo in both neoCLR engines after runtime parameter-origin specialization fixes. No compiler source or Runtime Contract changes.

- 2026-11-27: Qualify generic unit/object boxing in both neoCLR engines after native scalar-box admission. Signals native metadata-origin validation remains open; compiler source and Runtime Contracts are unchanged.

- 2026-11-27: Qualify independent internal callback adapters in both neoCLR engines after assembly-owned runtime name mapping. Complete Signals passes the interpreter; native unit boxing remains open. No compiler source or Runtime Contract changes.

- 2026-11-27: Qualify cross-assembly Identity<unit> and no-result calls in both neoCLR engines after preserving imported result shape. No compiler source or Runtime Contract changes.

- 2026-11-27: Qualify full-core neoCLR unit values and type tokens in both engines after imported-unit binding admission. Correct the Signals dependency diagnosis; compiler sources and Runtime Contracts remain unchanged.

- 2026-11-27: Qualify neoCLR dependent signature persistence and local Raven forwarding
  in both engines. Full Neo.Signals and SignalsDemo emit; imported execution remains
  blocked by runtime TypeSpec-owner admission. No compiler source or Runtime Contract changes.

- 2026-11-27: Qualify neoCLR structural type-valued attributes with full-core Raven
  tuple/function inspection in both engines. Required metadata feature 0x8000 needs
  updated readers; no compiler source, Runtime Contract or output-default changes.

- 2026-11-27: Qualify inherited introspection calls after neoCLR imported-reference
  upcast verification fix. No compiler source, Runtime Contract or format change.

- 2026-11-27: Document neoCLR nominal type-valued attribute migration and full-core
  Raven execution in both engines; record the runtime imported-ancestry verification
  gap. No compiler source, Runtime Contract or output-default changes.

- 2026-11-27: Record neoCLR serialized type-name syntax foundation and .NET parity
  fixtures. Attribute payload integration and Raven execution qualification remain open;
  no compiler source or support change.

- 2026-11-27: Record neoCLR type-valued attribute payload audit and remaining
  serialized-name/structural mapping work. No compiler source or support change.

- 2026-11-27: Qualify type/method generic-parameter annotations in neoCLR extended
  CLI, fixing prior metadata omission; authored and Raven consumers pass both engines.
  No compiler source, Runtime Contract or output-default change.

- 2026-11-27: Qualify property attributes and an expression-bodied Raven property
  retention consumer with explicit property targeting in both neoCLR engines; record
  unqualified property/getter attribute duplication for integration. No compiler source, Runtime Contract
  or output-default change.

- 2026-11-27: Qualify instance/static field attributes and a full-core Raven field
  retention consumer in both neoCLR engines. No compiler source, Runtime Contract
  or output-default change.

- 2026-11-27: Qualify return custom attributes in neoCLR extended CLI metadata
  with a full-core Raven retention consumer in both engines. No compiler source,
  Runtime Contract or output-default change.

- 2026-11-27: Record imported constructed struct isinst persistence and Raven
  pattern/unboxing checks in both neoCLR engines, including null and mismatch.
  No compiler source, Runtime Contract or output-default change.

- 2026-11-27: Record refreshed neoCLR implementation-library failures and the next
  reproduced metadata gap after generic import qualification. No compiler source,
  Runtime Contract or output-default change.

- 2026-11-27: Record imported constructed ldtoken support and full-core Raven typeof
  identity/argument checks in both neoCLR engines. No compiler source, Runtime
  Contract settings or output-default change.

- 2026-11-27: Record imported generic struct methods and constructed initialization
  support, with Raven mutation verified in both neoCLR engines. No compiler source,
  Runtime Contract setting or output-default change.

- 2026-11-27: Record constructed generic interface forwarding in both neoCLR engines,
  with local/imported dispatch and null controls. No compiler source, Runtime Contract
  or output-default change.

- 2026-11-27: Record constructed generic class method persistence and independent
  owner/method parameter scopes, with Raven forwarding in both neoCLR engines.
  No compiler source, Runtime Contract or output-default change.

- 2026-11-27: Record generic class import support and Raven forwarding validation
  through extended CLI. Compiler source, Runtime Contract settings and output
  defaults are unchanged; constructed generic method owners remain open.

- 2026-11-27: Record generic interface import persistence and Raven forwarding
  qualification in both neoCLR engines. No compiler source, Runtime Contract
  or default output change; constructed-owner and generic class imports remain open.

- 2026-11-27: Record imported generic global MethodSpec persistence and Raven
  forwarding execution in both neoCLR engines. No compiler source, Runtime Contract
  or default output change; generic interface imports remain separate work.

- 2026-11-26: Record four full implementation-library build failures against extended
  dependencies and distinguish compiler finality/call admission from imported generic
  metadata gaps. No compiler source, Runtime Contract or default output change.

- 2026-11-26: Record callvirt/MethodSpec persistence for local generic interface
  calls and full-core Raven execution in both neoCLR engines. Logging abstractions
  now emit. Compiler source, Runtime Contract and output defaults remain unchanged.

- 2026-11-26: Record ordinary parameter attributes/imported enum argument support
  in extended CLI. Raven reflection-retention sample passes both neoCLR engines;
  DI abstractions now emit. No compiler source or Runtime Contract change.

- 2026-11-26: Record selected-core RuntimeTypeHandle persistence and full-core Raven
  typeof execution in both neoCLR engines. Localization abstractions now emit; DI
  reaches parameter attributes. Compiler source and Runtime Contract are unchanged.

- 2026-11-26: Record extended CLI support for explicit parameter-array indexer
  markers and Raven execution in both neoCLR engines. No compiler source,
  Runtime Contract or default output selection change.

- 2026-11-26: Record nested imported TypeRef scopes and Raven member/field execution
  in both neoCLR engines, including the native uncaptured-owner fix. Configuration
  abstractions now emit; Localization advances to indexer parameter attributes.
  No compiler source, Runtime Contract or default output selection change.

- 2026-11-26: Record generic imported interface relationship/cast persistence and
  Raven coverage. Foundation libraries advance to nested imports, RuntimeTypeHandle
  declaration admission and generic virtual calls. No compiler source or Runtime
  Contract change.

- 2026-11-26: Record imported interface relationship/cast persistence and Raven
  consumer execution in both neoCLR engines. Neo.Options.Abstractions now emits;
  generic imported relationships/casts and nested imports remain migration gaps.
  Compiler source and Runtime Contract configuration are unchanged.

- 2026-11-26: Record full foundation-library emission blockers: imported interface
  relationships and nested core Some<T> signatures. Compiler source and Runtime
  Contracts remain unchanged; these are persistence gaps, not language restrictions.

- 2026-11-26: Add Raven coverage for constructed imported interface calls using
  the existing extended CLI TypeSpec/MemberRef path; no compiler change.

- 2026-11-26: Record imported interface dispatch qualification through extended CLI,
  including a Raven consumer; compiler source and Runtime Contracts unchanged.

- 2026-11-26: Add Raven coverage for imported generic struct construction and instance
  invocation through the existing extended CLI encoding; no compiler change.

- 2026-11-26: Record extended CLI imported struct construction and Raven coverage;
  compiler source and Runtime Contracts remain unchanged.

- 2026-11-26: Record extended CLI imported struct instance-call qualification with
  managed receivers and a Raven sample; compiler source and Runtime Contracts unchanged.

- 2026-11-26: Record native selected-core verification qualification: the full-core
  cancellation consumer now runs without duplicate bundled-core declarations;
  no compiler or Runtime Contract change.

- 2026-11-26: Qualify Raven constructor local initialization before base calls in both
  neoCLR engines. Native validation changes only; compiler and metadata contracts
  remain unchanged. Full-core duplicate-type investigation remains open.

- 2026-11-26: Qualify imported nongeneric class construction through the extended
  metadata bridge in both engines. Full-core allocation now compiles and passes the
  interpreter; native constructor-prefix validation remains a separate runtime gap.

- 2026-11-26: Record dependent-library integration probes: final/virtual Dispose is
  rejected while nonvirtual Cancel compiles; allocation separately exposes a neoCLR
  constructor persistence gap. Compiler changes remain deferred to integration.

- 2026-11-26: Qualify ordinary and generic imported struct field reads against extended
  neoCLR providers in both engines. Metadata bridge admission changes only; compiler
  source and Runtime Contracts are unchanged.

- 2026-11-26: Qualify imported generic instance and nongeneric static field access in
  extended neoCLR output, with provider contract validation and both-engine execution.
  Rebuild the metadata bridge; Raven source and Runtime Contracts are unchanged.

- 2026-11-26: Preserve owner-qualified member names during native linking; private free-function
  renaming no longer breaks collection constructors/getters. Qualify a direct Raven
  ArrayList<int> allocation against the full extended core in both engines.

- 2026-11-26: Persist fields storing imported nominal/constructed types in extended CLI.
  Keep external layout checks at dependency resolution; qualify authored storage
  and a Raven collection holder against the full core in both engines.

- 2026-11-26: Persist imported constructed-owner method calls as TypeSpec-owned MemberRefs
  with open signatures. Qualify authored/Raven static, constructor and direct-instance
  calls in both engines; compiler source and Runtime Contracts are unchanged.

- 2026-11-26: Support extended imported generic class/struct signatures using standard CLI
  GENERICINST and scoped TypeRefs. Validate provider arity/category and qualify
  authored/Raven nullable reference forwarding in both engines; member/storage
  migration and compiler finality projection remain open.

- 2026-11-26: Diagnose extended-core interface-property import: CLI final flags are preserved,
  but Raven currently drops finality in its symbol projection. Record Count/Capacity
  controls for integration handoff; no compiler or runtime semantics change.

- 2026-11-26: Qualify extended-core generic type-constraint inspection after the metadata
  reader's empty-bound fix. System.Data reaches an imported property projection/emission
  gap; record native/extended-core controls without changing compiler source.

- 2026-11-26: Qualify full extended-core loading and verification plus an imported
  Math.Max/array consumer in both neoCLR engines. Record the System.Data metadata
  type-constraint introspection gap; compiler source and defaults are unchanged.

- 2026-11-26: Qualify matching-pointer equality in neoCLR extended bodies with authored
  and Raven consumers. Compiler source and semantics are unchanged. Full System.Runtime
  decoding now succeeds; full-library runtime/default-format qualification remains open.

- 2026-11-26: Qualify existing RuntimeIterationContract array-backing selection through
  neoCLR extended metadata (#Nex 0x4000) and both execution engines. Compiler source
  and array semantics are unchanged; use a matching metadata writer/runtime reader.

- 2026-11-26: Qualify interface Self property emission against the corrected neoCLR
  runtime reader. Existing Runtime Contract mapping and Raven semantics are unchanged;
  full-core decoding progresses to constructed member matching.

- 2026-11-26: Qualify same-parameter generic/non-generic overload calls with neoCLR's
  corrected extended reader in both engines. Compiler source and semantics are unchanged;
  full-core decoding now advances to Self owner validation.

- 2026-11-26: Qualify method-scoped structural callback invocation with matching neoCLR
  readers. Full System.Runtime source emission now succeeds in extended CLI; compiler
  source is unchanged and full-core runtime/default-format qualification remains open.

- 2026-11-26: Qualify inherited interface implementation through a base method with
  neoCLR extended readers. The compiler already emits the required shape; no compiler
  source or Runtime Contract changes. Full-core progresses to a scoped MVAR gap.

- 2026-11-26: Qualify neoCLR source-core init-only property modifiers using local TypeDefs
  and object-initializer calls. Record constructor-context RAV0200 as an open compiler
  discrepancy against the language specification; compiler source is unchanged here.

- 2026-11-26: Qualify the production neoCLR NullableAttribute constructors, field aliasing
  and local attribute usage with Raven source in both engines. Compiler source is
  unchanged; the matching metadata writer resolves explicitly source-owned attributes.

- 2026-11-26: Qualify nullable source-core signatures and params calls with owned
  parameter-marker MethodDefs in neoCLR. The bounded fixture adds a Byte runtime
  contract; compiler source is unchanged and full class-library qualification remains open.

- 2026-11-26: Qualify source-core reference construction with the matching neoCLR
  owned Object constructor fix. Compiler source and Runtime Contract settings are
  unchanged; full-core/default-format qualification remains open.

- 2026-11-26: Preserve declaration modifiers after a newline-terminated type pattern;
  reuse the focused parser fix and tests from porting commit 5f65533a5 without merging
  the branch. Qualify source-owned String casts/type tests with the matching neoCLR
  TypeDef operand fix. Source-core nullable-attribute persistence remains open.

- 2026-11-26: Qualify source-core class/struct/enum consumers with implicit owned
  foundation TypeDefs in neoCLR extended metadata. Compiler source and Runtime
  Contract configuration remain unchanged; full-core qualification remains open.

- 2026-11-26: Qualify generic boxing against a source-owned neoCLR Object root with
  the matching extended writer/reader fix. Source-core Runtime Contracts and compiler
  code remain unchanged; other core token persistence gaps remain open.

- 2026-11-26: Qualify method-scoped constructed owners with neoCLR's extended
  GENERICINST/MVAR persistence using an explicit native-core runtime-contract project.
  Compiler code and generic semantics remain unchanged.

- 2026-11-26: Qualify source-owned Enum/ValueType foundations and concrete enums
  against the matching extended CLI readers in both neoCLR engines. Compiler code
  and Runtime Contract behavior are unchanged; the fixture uses source-core mode.

- 2026-11-26: Distinguish explicit properties by qualified metadata name, preserve
  constructed interface identity in CLR override matching, and include generic
  arguments in private explicit member names. Reuse the porting branch's duplicate
  property fix without merging it. Admit generic class owners for neoCLR explicit
  instance methods with matching extended MethodImpl support; contracts are unchanged.

- 2026-11-26: Admit ReturnType<T> locals and conversions to/from object in the portable
  planner under existing function-projection and boxing capabilities. Validate
  neoCLR projected boxing with the matching extended metadata implementation.

- 2026-11-26: Qualify nominal typeof expressions with neoCLR's extended CLI token
  persistence, including source-owned unit and local constructed types. Compiler
  behavior and Runtime Contract configuration remain unchanged.

- 2026-11-26: Admit generic declaration-pattern extraction in the portable planner
  through unbox.any, including implicit narrowing, while retaining capability checks.
  Qualify generic isinst against neoCLR extended VAR/MVAR TypeSpecs; ordinary CLR
  results and Runtime Contract configuration remain unchanged.

- 2026-11-26: Qualify named and nested tuple construction with neoCLR's structural
  TypeSpec constructor encoding. Existing Raven emission and Runtime Contract
  configuration remain unchanged.

- 2026-11-26: Qualify existing array type-test emission through neoCLR extended CLI
  SZARRAY TypeSpecs. Compiler semantics and Runtime Contract configuration remain
  unchanged; mutable-array invariance is preserved.

- 2026-11-21: Qualify local nominal generic method bounds through neoCLR extended
  GenericParamConstraint rows. Existing compiler emission and Runtime Contract settings
  are unchanged; full-core passes WithContext and reaches array type-test persistence.

- 2026-11-21: Qualify existing ReturnType<T> method/type projections through neoCLR
  extended CLI signatures. Compiler semantics and Runtime Contract settings are
  unchanged; matching readers preserve the projection until generic specialization.

- 2026-11-21: Qualify boxed constructed-struct type tests through neoCLR extended
  CLI isinst TypeSpec operands. Existing Raven pattern emission, generic ownership
  and Runtime Contract settings remain unchanged.

- 2026-11-21: Qualify existing `where T: func` declarations through neoCLR extended
  generic-parameter metadata. Compiler emission and Runtime Contract settings are
  unchanged; the matching metadata library preserves function-only constraints.

- 2026-11-21: Qualify method/function attributes through neoCLR extended CLI
  persistence. Existing Raven attribute emission and Runtime Contract settings are
  unchanged; the matching metadata reader/writer now preserve MethodDef-owned data.

- 2026-11-21: Admit reference-class virtual method groups in the portable planner
  when class virtual slots are supported. The neoCLR extended writer uses ldvirtftn;
  explicit base references keep the ordinary .NET fallback. Runtime Contract settings
  are unchanged. Tests cover capability gating and CLR derived-override dispatch.

- 2026-11-21: Qualify local explicit interface implementations through neoCLR
  extended MethodImpl metadata in both engines. Existing Raven emission and Runtime
  Contract settings remain unchanged; full-core reaches callable-target admission.

- 2026-11-21: Qualify unconstrained neoCLR generic boxing through extended CLI
  VAR/MVAR operands. Raven method/owner generic value and reference consumers execute
  in both engines with unchanged compiler emission and Runtime Contract settings.

- 2026-11-21: Qualify neoCLR extended parameter-array metadata for local and
  imported expanded calls in both engines. Existing compiler expansion and Runtime
  Contract configuration are unchanged; full-core reaches unconstrained boxing.

- 2026-11-21: Qualify existing named-tuple reads through neoCLR extended CLI
  ldfld/TypeSpec-owned field references in both engines. No compiler source or Runtime
  Contract changes; full-core now reaches CreateInstance parameter-array metadata.

- 2026-11-21: Qualify existing neoCLR floating conversions through standard
  conv.r4/r8/r.un in extended CLI, with Raven execution in both engines. Compiler
  source and Runtime Contract selection are unchanged; full-core reaches tuple.load.

- 2026-11-21: Qualify existing neoCLR value-constrained generic boxing/casts through
  extended CLI TypeSpec operands in both engines. Compiler source and Runtime
  Contract selection are unchanged. Full-core reaches convertDouble; split bootstrap
  Object/ValueType/Enum ownership remains an explicitly unqualified configuration.

- 2026-11-21: Qualify existing neoCLR method class/struct/new() constraints through
  extended CLI GenericParam flags in both engines. Compiler source and Runtime
  Contract configuration are unchanged; full-core advances to boxing/unboxing operands.

- 2026-11-21: Qualify existing neoCLR array Length emission with extended CLI ldlen
  persistence in both engines. Compiler source and Runtime Contract settings are
  unchanged. Full-core emission advances to Enum.Parse generic category constraints.

- 2026-11-21: Preserve ref/out contracts when emitting imported neoCLR module-level
  function calls. Extend the matching metadata authoring contract; ordinary .NET
  emission and Runtime Contract selection are unchanged. Artifact-only Raven calls
  execute in both engines; full-core emission advances to array.length persistence.

- 2026-11-21: Qualify artifact-only optional-argument imports against neoCLR's
  extended Param/Constant persistence, including nominal defaults, in both engines.
  Compiler source, Runtime Contract selection and runtime call arity are unchanged;
  full-core emission now reaches Result.TryGetOutput's out signature.

- 2026-11-21: Qualify existing neoCLR static-class emission and nullable Object calls
  with the updated metadata reader/writer. Selected-root construction executes in
  both engines; compiler source, Runtime Contract selection and .NET emission remain
  unchanged. Full-core/default-format qualification is still open.

- 2026-11-21: Document the companion neoCLR ArrayReflection.Create(TypeInfo, int)
  reference/runtime contract and remaining extended-CLI qualification gaps. Raven
  code generation and Runtime Contract selection are unchanged.

- 2026-11-21: Replace neoCLR CheckedStorage intrinsic mapping with the author's
  Array<T>.Create(length) factory and source-core NewArray<T> body, using standard
  initialized newarr. Ordinary .NET emission and Runtime Contract configuration are
  unchanged; matching core/reference bundles must be rebuilt. Raven default/aliasing
  checks pass both engines; full-core reaches parameter defaults.

- 2026-11-21: Qualify existing source-owned Value helpers in neoCLR extended CLI using
  typed pack/test/unpack encodings. No compiler source or Runtime Contract change.
  Full-core advances to array.reserve; .NET array semantics remain unchanged.

- 2026-11-21: Qualify generic typeof(T) through standard MVAR TypeSpec operands in
  neoCLR extended CLI and both engines. No compiler source or Runtime Contract changes;
  Value-operation encoding remains pending.

- 2026-11-21: Qualify artifact-only nullable reference imports using extended CLI
  NullableAttribute persistence and both neoCLR engines. No compiler source or Runtime
  Contract changes. Full-core now reaches unsupported value.pack.

- 2026-11-21: Record the confirmed nullable-annotation blocker in extended-CLI full-core
  emission and improved metadata writer diagnostics. No compiler source or Runtime
  Contract changes; annotation transport remains pending.

- 2026-11-21: Qualify compiler-generated terminal guards through neoCLR extended CLI
  ldstr/throw persistence, retaining the `fail` contract. Enum-match normal and failure
  paths run in both engines. No compiler source or Runtime Contract changes.

- 2026-11-21: Qualify existing generic method forwarding and structural tuple arguments
  with neoCLR extended CLI metadata. No compiler source, Runtime Contract or language
  changes. Full class-library emission now reaches unsupported `fail`; the format
  remains opt-in pending full qualification.

- 2026-11-21: Qualify ordinary floating-to-integer casts in extended CLI and both neoCLR
  engines, retaining existing truncation/saturation behavior. No compiler source or
  Runtime Contract changes; no target-specific cast workaround.

- 2026-11-21: Qualify existing MethodImpl(InternalCall) runtime-service emission in
  extended CLI with WriteLine execution in both neoCLR engines and interpreter MathAbs.
  No compiler source or Runtime Contract changes. Native math binding, generic calls
  and floating-to-integer lowering remain gaps.

- 2026-11-21: Qualify Self in constructed interface inheritance with the updated
  neoCLR metadata API and both execution engines. Record the existing RAV1504 implicit
  conversion gap in both output formats. Compiler source and Runtime Contracts are unchanged.

- 2026-11-21: Qualify existing generic interface inheritance, covariance and
  contravariance with the extended CLI writer in both neoCLR engines. Compiler source,
  Runtime Contracts and Raven semantics are unchanged. Full-core reaches a Self owner gap.

- 2026-11-21: Qualify ordinary System namespace classes against corrected extended CLI
  readers in both neoCLR engines. Intrinsic binding checks, compiler source and Runtime
  Contracts are unchanged. Generic interface and full-library admission remain open.

- 2026-11-21: Qualify existing local class/interface type constraints in extended CLI
  and both neoCLR engines. Standard GenericParamConstraint rows preserve the bounds;
  compiler source, Runtime Contracts and Raven semantics are unchanged. Full-core now
  reaches generic Sequence<T> interface admission.

- 2026-11-21: Qualify configured typeof with source-owned RuntimeTypeHandle storage
  in extended CLI and both neoCLR engines. The sample retains explicit primitive
  ownership and Runtime TypeOf contracts; compiler source and semantics are unchanged.
  Full-core now reaches ContextError<T> generic nominal constraints.

- 2026-11-21: Qualify existing unsafe pointer-field and function-parameter emission
  through standard extended CLI PTR signatures in both neoCLR engines. Compiler source
  and Runtime Contracts are unchanged. General pointer operations remain unqualified;
  full-core now reaches RuntimeTypeHandle nominal admission.

- 2026-11-21: Qualify existing nested generic struct emission against extended CLI
  in both neoCLR engines. Host metadata now persists explicit nested generic scopes;
  compiler source and Runtime Contracts are unchanged. Ordinary class capture under
  generic owners remains a pre-existing gap; full-core now reaches pointer-field storage.

- 2026-11-21: Qualify existing sealed class/interface families in extended CLI with
  required closed-TypeDef markers. Authored and Raven samples run in both neoCLR
  engines; external direct extensions reject while open branches remain extensible.
  Compiler semantics and Runtime Contracts are unchanged. Full-core now reaches
  nested generic declaration admission.

- 2026-11-21: Qualify existing class/struct/new() type constraints in extended CLI
  using standard GenericParam flags. Four Raven entrypoints pass both neoCLR engines;
  source emission and Runtime Contracts are unchanged. Function/nominal/method
  constraints and full-core closed-hierarchy admission remain separate gaps.

- 2026-11-21: Fix shared portable lowering of consumed unit-returning calls by
  materializing the selected Runtime Contract unit default after a no-result call.
  Ordinary method ABI and statement/discard behavior are preserved. Extended neoCLR
  unit storage has a matching persistence binding; full-core qualification remains open.

- 2026-11-21: Qualify existing static/readonly fields, explicit type initializers and
  closed-generic static access in extended CLI. Raven samples pass both neoCLR engines;
  compiler emission and Runtime Contracts are unchanged. Static field imports/addresses
  and full-core declaration/body gates remain open.

- 2026-11-21: Qualify native-integer field/conversion emission in extended CLI with
  IntPtr/UIntPtr bindings and common native stack semantics. Samples pass both neoCLR
  engines; compiler and Runtime Contracts are unchanged. Direct native arithmetic
  syntax remains unsupported by the frontend; metadata controls cover those opcodes.
  Full-core generic declaration/import/body gates remain open.

- 2026-11-21: Qualify explicit System.Runtime.Value bootstrap declarations and nominal
  default/field flows in both neoCLR engines with refreshed metadata persistence.
  Compiler emission and Runtime Contracts are unchanged; generic carrier operations,
  packing/unpacking, and full-core qualification remain open.

- 2026-11-21: Qualify existing intrinsic String constructor emission in extended CLI
  using starg receiver initialization and the Object base call. Explicit bootstrap
  ownership remains required; compiler semantics and Runtime Contracts are unchanged.
  Both neoCLR engines execute the sample. Full-core declaration/constraint gaps remain.

- 2026-11-21: Qualify extended CLI array fields and newarr/typed ldelem/stelem from
  existing Raven emission, including generic element loads, jagged arrays and shared
  contents in both neoCLR engines. Runtime Contracts and source semantics are unchanged.
  Other array opcodes and full-core declaration/constraint gates remain open.

- 2026-11-21: Qualify init-accessor declarations in extended CLI using required
  IsExternalInit return modifiers and exact property associations. Both neoCLR engines
  execute Raven consumers and authored generic setter calls. Compiler assignment rules
  and Runtime Contracts are unchanged; full-core array/constraint gaps remain open.

- 2026-11-21: Clarify full-core migration gates: KeyValuePair<K,V> is blocked by
  init-only setters, with independent constraints/array-field gaps. First-error order
  varies and does not establish previous-gap completion. Document improved metadata
  diagnostics without claiming new compiler or runtime support.

- 2026-11-21: Qualify readonly instance-field initialization and reads in both neoCLR
  engines with existing Raven emission and runtime verification. Runtime Contracts
  are unchanged. Full-core emission passes Range and now stops at KeyValuePair<K,V>
  declaration admission; complete-library/default-format qualification remains open.

- 2026-11-21: Qualify constructed generic field storage, replacement and nested
  owners in both neoCLR engines using existing Raven emission. Compiler semantics
  and Runtime Contracts are unchanged; full-core emission now reaches readonly
  System.Range.start. Full-library/default-format qualification remains open.

- 2026-11-21: Qualify wide integer storage and signed/unsigned CLI I8 operations from
  Raven in both neoCLR engines using the extended metadata writer. No compiler semantic
  or Runtime Contract changes. Full-core emission advances to HashSet<T>.comparer
  storage; complete core and default-format qualification remain pending.

- 2026-11-21: Qualify Raven generic callable-field initialization, replacement, return
  and invocation in both neoCLR engines without compiler semantic or Runtime Contract
  changes. Extended metadata now preserves owner-scoped callable signatures and validates
  invocation scope. Full-core emission advances to Int64 field storage; complete core
  qualification and the default-format change remain pending.

- 2026-11-21: Qualify extended CLI generic properties/indexers with Raven consumers in
  both neoCLR engines. Existing source-core memory-view markers now persist explicitly;
  the full-core writer advances past ReadOnlySlice<T> to function-valued field storage.
  No compiler semantic or Runtime Contract changes. Full view-body/import qualification
  and native non-byte view support remain open.

- 2026-11-21: Qualify Raven nominal struct defaults through extended CLI initobj
  TypeDef operands in both neoCLR engines. Authored TypeRef Object and local class
  reset controls agree with .NET; no compiler source semantics or Runtime Contract
  configuration changes. Full-core/default-format qualification remains pending.

- 2026-11-21: Record neoCLR GenericParam/VAR and local GENERICINST persistence, including
  type arity identity, generic defaults, fields and constructed newobj/call/callvirt.
  Raven-emitted class/struct constructors and static/virtual calls now execute in both
  engines, including open-owner forwarding and tuple storage. Exact declaration binding
  and native specialization preserve overload identity after substitution. No compiler
  source semantics or Runtime Contract changes are required. Imported generic owners,
  MethodSpec, constraints and full-core qualification remain migration work.

- 2026-11-21: Document neoCLR extended CLI floating arithmetic qualification and the
  native remainder fix. The Raven sample runs in both engines with existing emission;
  no compiler semantics or Runtime Contract changes are required.

- 2026-11-21: Record neoCLR’s internal nominal declaration/body split and unchanged
  Raven fixture execution, followed by exact-identity dependency declaration lookup.
  Internal signature collection now uses the catalog for an ordinary struct forwarding
  test, now followed by explicit PE-set loading and qualification in both engines.
  With the updated metadata reader/writer, a newly compiled Raven imported-struct
  forwarding consumer runs in both engines. No compiler source change is needed.
  Imported ordinary struct boxing/type-test/unboxing now also runs in both engines
  using the updated metadata writer, with guest null/mismatch checks. Primitive/enum
  operands and unresolved cycles remain open; Raven semantics and Runtime Contract
  configuration are unchanged. Resolve qualified bootstrap primitive signature symbols
  through explicitly selected native providers; imported Character forwarding now
  compiles and runs in both engines. Add a standalone driver regression; UTF-8
  grapheme semantics and .NET emission remain unchanged. Admit the fieldless ValueType
  foundation co-owned by the explicitly selected Object provider during native emission.
  Add a driver regression for selected-root Character boxing and missing-owner rejection;
  the matching neoCLR writer preserves the selected Object scope in both engines.
  With the updated metadata library, Raven imports extended nominal scalar literal
  fields and executes NaN/infinity comparisons in both engines; no compiler source
  change is needed. Actual full-core emission now reaches ReadOnlySlice<T> metadata.

- 2026-11-21: Record the neoCLR imported-value loader audit and declaration-first
  resolution plan. No compiler behavior or extended import support changes.

- 2026-11-21: Qualify local struct boxing, value type tests and unbox.any copy
  isolation through extended CLI in both engines. Compiler semantics are unchanged;
  imported Character/value classification remains a migration gap.

- 2026-11-21: Correct the direct-instance-import evidence link after separating it
  from earlier instance-call qualification logs.

- 2026-11-21: Qualify direct imported reference-instance calls through extended CLI
  with an explicitly owned String provider and separate Raven consumer in both
  engines. Compiler code is unchanged; reduced union emission reaches Character isinst.

- 2026-11-21: Qualify reference isinst through neoCLR extended CLI with class/String
  matches and misses in both engines. Compiler code and Runtime Contract settings
  are unchanged; reduced union emission next reaches String.Replace instance imports.

- 2026-11-21: Qualify external Object arguments/returns and castclass Object in neoCLR
  extended CLI with Raven execution in both engines. Compiler source and Runtime
  Contract settings are unchanged; reduced union emission next reaches isinst.

- 2026-11-21: Qualify nominal static method imports through neoCLR extended CLI in
  both engines using ordinary TypeRef/MemberRef ownership and separate Raven libraries.
  No compiler source or Runtime Contract changes. Reduced union emission advances
  past static String.Concat ownership to an external System.Object signature gap.

- 2026-11-21: Qualify a source-owned System.String provider through neoCLR extended
  CLI in both engines using existing explicit bootstrap ownership and m_value lowering.
  No compiler source or Runtime Contract changes. UTF-8 storage and Object ancestry
  remain intact; full-core admission next reports generic TaskRunWork<T>.

- 2026-11-21: Qualify scalar instance fields and I4 conv.u4 through neoCLR extended
  CLI in both engines. The adapter preserves truncation and floating storage rounding;
  no compiler source or Runtime Contract changes. Full-core emission now reaches
  System.String declaration admission; nullable String and wider fields remain gaps.

- 2026-11-21: Qualify byte tags, nested struct fields and ordinary ldflda through
  neoCLR extended CLI in both engines, preserving value-copy semantics. No compiler
  source or Runtime Contract changes. Reduced union emission now reaches imported
  instance methods; complete nominal unions and class-library emission remain open.

- 2026-11-21: Qualify nongeneric struct Object overrides through neoCLR extended CLI
  in both engines with ordinary reused slots and direct managed-receiver calls.
  No compiler source or Runtime Contract change. Full-core and reduced union emission
  advance to the nominal field-storage guard; boxed/constrained bodies remain gaps.

- 2026-11-21: Qualify existing nested class/struct emission through neoCLR extended
  CLI in both engines. No compiler source, source semantics or Runtime Contract
  change. Standard NestedClass rows retain lexical ownership and logical module
  mapping; complete nominal union carriers and generic/imported nesting remain gaps.

- 2026-11-21: Fix standalone neoCLR ownership selection for System.Character and
  normalize source-provider signatures to canonical grapheme storage. Recognize the
  explicitly selected CLI Character value provider only for neoCLR; preserve .NET and
  unrelated type identities. Add a driver probe and target/profile checks. Extended
  grapheme persistence runs in both engines; full-core compilation next rejects
  System.Text.EncodingError. The isolated CLI bootstrap remains provisional.

- 2026-11-21: Qualify existing local Int32 enum attribute arguments through neoCLR
  extended CLI in both engines, preserving nominal identity and data-only inspection.
  No compiler source or Runtime Contract changes. Full-core emission advances to
  System.Character; imported/named enum arguments remain gaps.

- 2026-11-21: Qualify existing local Int32 enum emission in neoCLR extended CLI,
  preserving Flags, aliases, signed/unnamed values, calls, locals and fields in both
  engines. No compiler source or Runtime Contract change. Imported/wider enums,
  source-owned System.Enum and enum-valued attributes remain migration gaps.

- 2026-11-21: Qualify existing type-attribute emission in neoCLR extended CLI for
  classes, structs and interfaces, including primitive fixed/named arguments and
  inspection without constructor execution. Both engines pass; compiler source and
  Runtime Contract configuration are unchanged. Enum payloads/full-core support remain gaps.

- 2026-11-21: Qualify existing source-owned SByte Read/Replace emission against
  neoCLR extended primitive bindings in both engines, including signed boundaries.
  Document explicit bootstrap ownership, unchanged Runtime Contract configuration
  and the incomplete full-core migration; no compiler source change.

- 2026-11-21: Qualify existing struct Copy/ldobj emission in neoCLR extended CLI
  in both engines. Document separate metadata-authored stobj coverage and remaining
  storage/primitive gaps; no compiler or Runtime Contract configuration change.

- 2026-11-21: Qualify existing narrow-integer signatures and conversion emission in
  extended CLI with both neoCLR engines. Preserve Runtime Contract configuration
  and constant-overflow diagnostics; document the remaining primitive/provider gaps.

- 2026-11-21: Document the source-owned primitive migration audit and the isolated
  narrow-integer probe: native emission succeeds, extended signatures still reject.
  Record prerequisites and planned validation without claiming new compiler support.

- 2026-11-21: Qualify existing property/accessor emission with neoCLR extended CLI
  property tables in both engines, without compiler or Runtime Contract changes.
  Record the full-core build's next System.SByte declaration guard and remaining
  init-only, attribute and broader source-core migration gaps.

- 2026-11-21: Qualify existing source-owned Object emission with extended CLI's
  baseless declarations and protected constructor mapping in both neoCLR engines.
  No compiler or Runtime Contract change. Record the full-core build's next
  HebrewCalendar declaration guard and the remaining migration limits.

- 2026-11-21: Qualify existing String signatures/literal emission and explicit core
  Object ancestry through neoCLR's extended CLI backend in both engines. No compiler
  or Runtime Contract change; document UTF-8 limits and the remaining source-root gate.

- 2026-11-21: Qualify existing local attribute emission and explicit construction
  against the extended neoCLR MethodDef/Attribute-base persistence slice in both
  engines. No compiler or Runtime Contract change; full-core encoding now reaches
  source-owned System.Object admission. Record remaining migration limits.

- 2026-11-21: Emit existing physical `[module: ...]` annotations through the neoCLR
  metadata API and import them through IModuleSymbol. Preserve separate assembly
  attributes and Runtime Contracts. Qualify the bounded extended CLI path and atomic
  legacy-native rejection; document primitive/external-constructor limits and the
  remaining legacy/extended dependency identity gap.

- 2026-11-21: Port finite Double module constants to standard CLI literal/Constant rows,
  preserving namespaces through required #Nex feature 0x80, visibility and exact bits.
  Qualify constant-only libraries and existing Raven imports/inlining in both engines.
  Older extended readers reject the new feature; full-core assembly attributes remain pending.

- 2026-11-21: Add temporary Raven project selection for extended CLI through the existing
  backend, preserving native defaults and Runtime Contracts. Qualify project-built
  Raven in both engines and record the full System.Runtime encoding failure. Require
  extended CLI as the eventual neoCLR default and removal of redundant format options.

- 2026-11-21: Qualify existing reference-field emission with extended neoCLR metadata
  in both engines, including class sharing and struct copies. Record full class-library
  compilation as the end-to-end gate and project format selection as a remaining gap.

- 2026-11-21: Qualify existing interface implementation/cast/call emission against
  extended neoCLR metadata in both engines, including inherited virtual and nonvirtual
  class implementations. No compiler or Runtime Contract changes; record bounded
  final-slot projection and remaining interface/value/generic gaps.

- 2026-11-21: Preserve abstract overrides in neoCLR metadata emission by consolidating
  virtual/abstract/override declarations around standard CLI flags. Qualify .NET and
  neoCLR abstract dispatch without changing language semantics or Runtime Contract
  configuration; document remaining metadata/reference-projection gaps.

- 2026-11-21: Qualify existing local inheritance, base initialization, class views
  and overrides through neoCLR extended CLI in both engines. No compiler semantic
  or Runtime Contract changes; document remaining abstract/interface/generic gaps.

- 2026-11-21: Qualify existing open-class virtual-method emission in neoCLR extended
  CLI with standard Virtual/NewSlot flags and callvirt. Both engines preserve calls;
  no Raven semantic or Runtime Contract configuration changes are required.

- 2026-11-21: Qualify existing Raven direct instance-method emission through neoCLR
  extended CLI. Class references and mutable struct receivers preserve their behavior
  in both engines. No compiler or Runtime Contract configuration changes.

- 2026-11-21: Remove the portable callable planner's extra primitive-only tuple
  restriction. Tuple elements now retain their nominal identities and recursively
  require the selected target's existing capabilities. Qualify .NET tuple forwarding
  and neoCLR root class/struct extended CLI persistence, including struct copy mutation
  and nominal tuple forwarding. Runtime Contract configuration and source semantics
  are unchanged; broader nominal member and generic persistence remains unfinished.

- 2026-11-21: Qualify local nongeneric interface inheritance in neoCLR extended CLI
  via standard InterfaceImpl rows. Raven diamond Self contracts pass both engines;
  compiler semantics and Runtime Contract configuration remain unchanged. Generic
  and external bases and full Self executable emission remain migration gaps.

- 2026-11-21: Record neoCLR's native nongeneric Self lowering correction, qualified
  against the existing Raven-emitted extended CLI Self contracts. No compiler,
  Runtime Contract configuration, source semantics or metadata encoding changes.

- 2026-11-20: Qualify existing interface-owned Self/Self[] declaration emission to
  extended CLI, using the existing explicit RuntimeSelfTypeContract. Test decoded
  contracts with native-IR generic dispatch in both engines; document remaining
  dispatch/generic metadata gaps and retain nullable-reference custom attributes.

- 2026-11-20: Qualify existing neoCLR callback binding and invocation in extended CLI
  bodies using standard instructions, including local/imported and nested callbacks.
  Record static-target limits and matching behavior in both engines and .NET.
  No compiler source, language semantics or Runtime Contract configuration change.

- 2026-11-16: Qualify existing neoCLR structural function imports and nested callback forwarding
  against extended CLI signatures in both execution engines and ordinary .NET
  delegate transport. Document remaining native body emission limits; no compiler
  source, Runtime Contract configuration or Raven semantics change.

- 2026-11-15: Qualify public-metadata-API-authored finally regions through the
  existing Raven consumer in both neoCLR engines and on .NET. This adds no compiler
  or language change: Result, exception-free policy and Runtime Contract settings
  remain unchanged; native-format finally output remains unsupported.

- 2026-11-14: Qualify neoCLR metadata regression fixes with 23 Raven pointer and
  constraint tests and both-engine Boolean samples. Primitive interface-bound
  validation and method introspection are corrected; language semantics, compiler
  code and Runtime Contract settings remain unchanged.

- 2026-11-14: Qualify a Raven namespace-function consumer of bounded CLI normal-exit
  finally in both neoCLR engines and .NET. Preserve exception-free neoCLR target
  policy and unchanged Runtime Contract/compiler settings; document EH inspection
  separately from unsupported catch/filter/fault execution and panic unwinding.

- 2026-11-14: Qualify a Raven consumer of namespace-level switch functions with
  matching extended CLI and native metadata in both neoCLR engines. The same
  source executes on .NET through a static facade over the CLI switch bodies.
  Compiler code, match lowering, Runtime Contract settings and native defaults
  are unchanged; the ordinary .NET namespaced-global projection import gap is
  documented separately from switch support.

- 2026-11-14: Admit nullable array locals through portable lowering's existing array
  capability and nullable ABI projection. Preserve source nullability, ordinary .NET
  emission and Runtime Contract defaults. Qualify Raven null flows on .NET and both
  neoCLR engines/formats with matching extended CLI metadata support; nullable
  signature annotations remain outside that extended profile.

- 2026-11-14: Admit built-in array ==/!= in neoCLR portable lowering behind the
  explicit AllowsArrayReferenceEquality capability (default off for other adapters).
  Matching metadata writes CLI identity comparisons or native ref.eq. Preserve
  overloaded equality and ordinary .NET emission; verify the same Raven source
  on .NET and both neoCLR engines with alias, equal-content and null cases.

- 2026-11-14: Qualify extended floating comparison branches with Raven Single/Double,
  NaN, signed zero, infinities and local/call boundaries in both neoCLR engines.
  Matching metadata uses standard CLI floating signatures/literals and typed fusion
  with .NET unordered semantics. Raven lowering, Runtime Contract settings, native
  defaults and ordinary .NET emission remain unchanged.

- 2026-11-14: Qualify UInt32 signatures and unsigned I4 comparison branches with
  Raven high-bit comparisons, locals, calls and returns in both neoCLR engines.
  The matching metadata library owns persistence and stack normalization; Raven
  semantics, Runtime Contract settings, native defaults and .NET behavior stay
  unchanged. Floating-point unordered behavior remains unqualified.

- 2026-11-14: Qualify signed I4 comparison branches in neoCLR extended metadata
  against Raven's six integer relations in both engines and persistence formats.
  The metadata writer fuses adjacent comparison/branch pairs without crossing
  labels; Raven binding, Runtime Contract settings, native defaults and .NET
  behavior remain unchanged. Unsigned ordering and wider comparisons remain gaps.

- 2026-11-14: Qualify extended CLI branch persistence with conditionals, early
  returns, loops, break/continue and short-circuit expressions in both neoCLR
  execution engines. Keep binding, Runtime Contract settings, native defaults
  and ordinary .NET behavior unchanged. The probe now accepts extended branches
  and uses Int64 signatures for atomic unsupported-profile rejection.

- 2026-11-14: Qualify neoCLR CLI Boolean stack alignment using Raven literals,
  negation, comparisons (including <=/>=/!=), locals and calls in both engines
  and native/extended output. Boolean signatures remain distinct; the matching
  runtime uses Int32 evaluation values. Move the atomic unsupported-body probe
  to branching. Binding, Runtime Contract settings, native defaults and ordinary
  .NET behavior are unchanged; extended input branches remain a profile gap.

- 2026-11-14: Qualify signed Int32 division/remainder through neoCLR extended
  CLI persistence, preserving native results and fault codes in both engines.
  Move the atomic unsupported-body probe to comparison now that division emits.
  Binding, Runtime Contract settings, native defaults and .NET behavior are unchanged;
  neoCLR's existing minimum-value remainder/-1 overflow fault is preserved.

- 2026-11-14: Qualify existing Int32 left/signed-right shifts through neoCLR
  extended CLI persistence, comparing previous native output and new extended
  output in both engines. Sign extension and masked counts are unchanged, as are
  binding, Runtime Contract settings, native defaults and the .NET target.

- 2026-11-14: Qualify existing Int32 bitwise operators and Boolean AND/OR/XOR
  through neoCLR extended CLI persistence, including both-engine masks, sign bits
  and Boolean truth tables. Requires the matching bitwise-capable metadata writer
  and runtime, including native Boolean admission. Raven binding, Runtime Contract
  settings, native output defaults and .NET semantics are unchanged.

- 2026-11-14: Qualify parameterized Int32 add/subtract/multiply/negate through
  neoCLR's extended CLI writer, including overflow wrapping in both execution
  engines. Update the atomic unsupported-body probe to use division, which remains
  outside that output profile. Compiler binding, Runtime Contract configuration,
  native output defaults and ordinary .NET semantics are unchanged.

- 2026-11-14: Add opt-in neoCLR extended-CLI persistence through the direct compiler
  driver's --extended-cli flag and NeoClrEmitOptions.OutputFormat. Global tuple and
  scalar-union forwarding libraries preserve parameter names and scoped imports;
  unsupported bodies/declarations fail atomically. Native output remains the default,
  ordinary .NET behavior is unchanged, and project output selection/logical module
  manifests remain unqualified. Rebuild C# emitter hosts for the extended constructor
  signature; use matching neoCLR Param-capable readers/writers. Validate on unified
  main with both neoCLR execution engines; no porting-branch integration.
  Qualify vector-array forwarding against the matching SZARRAY-capable metadata API
  without compiler changes; retain NEOMETA001 for unsupported jagged callable imports
  and document the distinction between compiler and runtime/metadata support.
  Subsequently close that jagged callable-import gap by recursively admitting vector
  elements in neoCLR's symbol-only emission contract. Preserve rank/fixed-length
  checks, native defaults and .NET behavior. Add a compiler regression probe and
  qualify Raven jagged forwarding and outer-array identity in both neoCLR engines.
  Clarify that existing mixed-format rejection is import-path-specific.
  Qualify explicit namespace/module manifests with the matching #Nex-capable metadata
  writer: preserve namespaced forwarding functions and empty declarations without
  compiler semantic changes, and replace the old rejection probe with preservation
  checks. Older metadata readers reject required feature bit 0x10.
  Qualify scalar/tuple locals against the matching StandAloneSig-capable extended
  writer without changing compiler semantics. Raven stores/reassigns imported tuple
  results and retains typed locals in both execution engines; broader bodies and
  local debug scopes remain gaps.

- 2026-11-14: Add neoCLR source-owned PackValue<T> emission and explicit checked
  casts from the selected core System.Runtime.Value to a represented type. Emit native
  value.pack/value.unpack; implicit conversions, numeric coercion and Object boxing
  are unchanged. Ordinary .NET conversion behavior remains unchanged. The selected
  primitive-owner Runtime Contract key moves to System.Runtime.Value; use matching neoCLR
  metadata/runtime artifacts. The structural Value consumer qualifies the facade
  across interpreter and native execution; borrowed payloads remain restricted.
  Admit nonvirtual generic value-receiver calls through the native capability;
  intersection packing uses inference (explicit intersection arguments remain a gap).

- 2026-11-14: Fix native imported generic base emission when its type argument is
  an application-owned type not yet declared by the emitter. Resolve source type
  identities on demand instead of indexing an incomplete declaration table.
  Add a cross-assembly generic-base probe; its consumer executes to 42 in neoCLR's
  interpreter. This is target-owned emission; .NET behavior and Runtime Contract
  configuration are unchanged. Also emit and import native typeof constructor
  arguments as owned type identities, enabling JSON converter attributes on types
  and properties. Validate compiler-produced attributes through symbol import and
  the native JSON consumer. Named type arguments, generic attribute declarations
  and CLI blob projection remain unqualified.

- Port runtime-unit projection to Raven and fix both implementations to preserve
  pinned-local metadata and project event signatures to the selected unit type.
  Keep CLI no-result returns and type-wrapper semantics intact.

- Port explicit-reference assembly resolution for final PE writing to Raven,
  retaining identity matching, fallback and per-writer cache ownership. Reuse the
  requested full identity within each resolution call in both implementations.

- Port target composition and configuration diagnostics to Raven behind an internal
  per-compilation service contract. Preserve .NET defaults, neoCLR native-input
  restrictions, semantic-provider identity and metadata reuse ownership.

- Port .NET compilation-service composition to Raven with explicit metadata and
  emission dependencies shared by both implementations. Preserve lazy setup,
  metadata reuse ownership and the default .NET target.

- Port semantic-reference dispatch and compilation references to Raven, retaining
  native-only input rejection, composite CLI dispatch, provider failure propagation,
  compilation ownership and equality. The reference-provider contract is unchanged.

- Port CLI runtime contracts and their .NET/neoCLR policies to Raven behind an
  internal semantic-services boundary. Preserve configuration validation, target
  capabilities, special-type mappings, normalization, slice helpers and runtime
  introspection member selection; .NET remains the default target.

- Parse qualified property patterns in control-flow headers, including negated
  and generic type heads, without mistaking the member clause for the statement
  body. Apply the correction to both C# and Raven parsers and retain empty-body
  and identifier-only-body behavior.

- Resolve static fields and properties through a same-named type when the simple
  receiver also names a value of that exact type, extending the enum-constant
  rule without evaluating the instance getter. Preserve ordinary lookup for
  differently typed values and qualified instance receivers.

- Port compilation options, .NET defaults and the experimental neoCLR profile to
  Raven with shared option-copy and runtime-failure policy contracts. Fix
  `WithTargetCoreAssemblyName` ignoring its explicit unit-contract argument in
  both implementations; omitted/null arguments preserve the existing selection.

- Port compiler performance instrumentation to Raven, preserving atomic updates,
  volatile reads, conditional recorder metadata and snapshot value semantics.
  Shared contracts cover disabled behavior, concurrent increments and resets.

- Port .NET emitter validation and option dispatch to Raven behind an explicit
  compilation-service contract, preserving target diagnostics, rejection ordering,
  core identity selection and caller-owned stream behavior.

- Port emission options and backend contracts to Raven, preserving defensive core
  identity copies, copy-time validation and lazy resource snapshots.

- Separate .NET metadata lifecycle from emitter composition and port that lifecycle
  to Raven. Preserve lazy reference loading and metadata-session reuse while keeping
  hosts, projectors and semantic symbols local to each compilation.

- Port .NET host runtime services to Raven, preserving assembly registration,
  host-local cache ownership and runtime type resolution. Align nullable input
  annotations with existing registration behavior and reuse the assembly name
  within each registration call in both sources.

- Port host runtime assembly-path selection to Raven with shared filesystem tests.
  Compute each framework candidate's filename once and use a local value tuple
  in both implementations, preserving exact-version and fallback ordering.

- Port the .NET semantic metadata loader and file/image metadata references to
  Raven behind an explicit host-registration contract. Preserve reference equality,
  session reuse and per-loader symbol ownership; avoid repeated linear fallback
  path membership checks in both implementations.

- Port the reflection type loader to Raven, preserving host services, symbol
  caches, nullable metadata and tuple names. Extract its existing interface
  declaration record into matching standalone source files, and retain implemented
  interfaces under enclosing nullable contexts without losing nullable arguments.

- Apply value-aware constant conversions to return values and expression-bodied
  methods, accepting in-range integer constants for narrower return types while
  retaining range checks and rejecting nonconstant narrowing.

- Parse tuple-element array allocations such as `(string?, int)[](count)` as
  type invocations, preserving tuple shape and default-initialized storage.

- Separate reflection-loader host and target policies behind matching C#/Raven
  service contracts, retaining compilation-owned selection and loader-owned caches.

- Preserve full assembly identities and closed generic arguments in reflection
  cache keys, and reuse successfully resolved closed nested types. Port reflection
  identity and nested generic helpers to Raven alongside the C# bootstrap sources.

- Port PE module/assembly ownership and friend-assembly access to Raven. Keep
  reference discovery behind a provider contract; refresh global namespaces when
  modules change and continue assembly type lookup after a module miss.

- Port imported named types, arrays, union cases and companions to Raven behind
  reflection provider contracts. Preserve lazy resolution and share extension
  classification and safe attribute retrieval with the C# bootstrap compiler.

- Support existing fields, properties and indexers in deconstruction assignments,
  preserving ordinary write restrictions and receiver/index, conversion and store
  ordering. Update both C# and Raven parsers.

- Port union import metadata and backing-field helpers to Raven, preserving
  provider validation and legacy case-name compatibility.

- Preserve block-expression indexer arguments in discarded assignments, fixing
  invalid CLI code for by-ref and ordinary indexers.

- Isolate imported named-type runtime policy behind a reflection provider contract
  and port shared special-type classification to Raven, preserving .NET defaults
  and the existing neoCLR CLI tuple compatibility rule.

- Port closed-hierarchy metadata reading to Raven. Preserve nested generic type
  arguments and escaped commas when importing legacy permitted-subtype names.

- Port imported namespace lookup to Raven behind explicit provider/module
  contracts. Retry failed metadata loads instead of caching an incomplete
  namespace, and reuse qualified namespace names within each load in both sources.

- Port imported method symbols to Raven behind a reflection method-resolution
  contract, preserving lazy metadata/signature behavior. Read reflected async
  return types once per classification in both implementations.

- Port symbol lookup-identity helpers to Raven, preserving signature-free provider
  declaration keys and shared nominal/structural type-key behavior.

- Recognize imported init-only setters consistently through both PE method
  constructor paths. Share method-kind classification with the Raven port and
  require the full `IsExternalInit` modifier metadata name.

- Port imported parameter symbols to Raven, preserving defaults, ref/scoped flags
  and target-specific bootstrap callback transport. Fix built-in reference equality
  between types connected by a standard reference conversion in both compilers.

- Port imported property symbols to Raven behind a reflection resolution contract.
  Fix sequence patterns and deconstruction on interfaces whose count property is
  inherited, including `IList<T>` and `IReadOnlyList<T>`.

- Port imported event symbols to Raven behind a reflection event-resolution
  contract, retaining accessor references and explicit-interface matching.

- Port imported field symbols to Raven behind a reflection field-resolution
  contract, preserving type caching, runtime lookup retries and metadata flags.

- Port the PE symbol base and documentation adapter to Raven behind reflection
  host contracts; preserve member IDs, cached documentation and union fallback.

- Dispatch source type parameters to `VisitTypeParameter` in both visitor forms
  and both compiler implementations, preserving default visitor fallback.

- Port imported generic-parameter symbols to Raven behind contextual reflection
  resolver and method-identity contracts, retaining generated visitor dispatch.

- Port PE assembly-state caching and extension-container discovery to Raven; fix
  nested conversion containers being dropped during file-backed metadata lookup
  in both implementations.

- Preserve the original instance when nested lambdas create child closures, and
  capture escaped `@self` parameters as ordinary parameters.

- Accept `nameof(...)` constant patterns in both parsers, including pattern
  combinators, property patterns and match arms.

- Fix query-order-dependent property override errors when an intermediate source
  base has not yet resolved its own base type. Preserve virtual/interface dispatch.

- Extract and port the immutable PE type/namespace index to Raven, preserving
  lookup ordering, generic arity and assembly-host cache ownership.

- Diagnose forbidden names in function-type parameter lists and preserve their
  source text/comments during recovery in both C# and Raven parsers.

- Port extension-property accessor grouping to Raven, preserving CLR signature
  matching and record equality while avoiding repeated parameter reflection.

- Fix generic type names longer than 20 lookahead tokens being misparsed, including
  nested generic, named-tuple and function-type arguments, in both compiler sources.

- Port PE parameter-conversion shortcuts to Raven and let unproven conversions
  fall back to full symbol analysis instead of rejecting valid candidates.

- Port CLR overload-priority reading to Raven behind a shared, independently tested
  helper; preserve virtual base-definition lookup and metadata-only fallback.

- Port PE accessibility mapping to Raven and fix imported properties/events being
  classified by only their first accessor. Preserve individual accessor restrictions.

- Port PE explicit-interface name formatting to Raven with shared CLR reflection
  coverage for constructed/nested generics and array shapes.

- Port the lazy documentation entry cache using a Raven function-type factory,
  preserving independent modes, immutable snapshots and thread-safe initialization.

- Fix initializer lambdas sharing a generated identity and executing the wrong
  callback body; apply declaration-aware naming in both C# and Raven implementations.

- Fix initializer lambdas losing their lexical containing type, causing private
  primary-parameter captures to fail at runtime or use the wrong generic context.

- Port documentation symbol collection to Raven, preserving lazy traversal,
  filtering and source-before-macro duplicate precedence.

- Port external documentation file writing and rendering to Raven behind explicit
  entry inputs, preserving Markdown sidecar schema and XML rendering behavior.

- Allow a final variadic parameter after optional parameters, matching C# parameter
  ordering while preserving the restriction on ordinary required parameters.

- Port documentation-comment validation to Raven behind explicit parse options,
  retaining semantic-model integration and existing diagnostic behavior.

- Complete the Raven documentation-ID builder port with compiler-symbol identities,
  preserving source extension names and explicit .NET/neoCLR namespace ownership.

- Port reflection-based documentation IDs to Raven, separating CLR reflection
  helpers from compiler-symbol identity policy and preserving existing encodings.

- Port the format-neutral documentation model and loader to Raven. **Breaking API
  behavior:** RavenDocumentation now uses value equality and hashing over provenance
  and ordered content in both implementations, replacing reference equality.

- Port documentation display formatting to Raven, preserving XML fallback,
  Markdown sections and encoded documentation links under shared C# tests.

- Port Markdown documentation classification to Raven. Fix link-like text inside
  inline code being highlighted as a link, in both implementations.

- Port documentation record models, XML/Markdown structure extraction and plain-text
  conversion to Raven, with shared value-semantics and rendering contracts.

- Discover user-defined conversions on nullable reference types, preserving their
  annotated signatures and null-input behavior (including XAttribute-to-string casts).

- Port the external documentation cache to Raven behind a PE identity adapter,
  preserving fingerprint invalidation and lazy physical union-case fallback.

- Port Markdown sidecar loading, locale fallback, front matter and filename hashing
  to Raven. Fix empty front-matter blocks remaining in rendered body text after a
  compiler writer/parser round trip, in both implementations.

- Port XML documentation sidecar reading and Markdown formatting to Raven, with
  shared coverage for lookup, malformed inputs and rendering. Annotate failed
  member lookups as nullable while preserving the existing fallback behavior.

- Port submission locals, synthesized macros and structural-function properties
  to Raven. Preserve state forwarding and documentation fallback; correct the
  structural Function getter's symbol kind to PropertyGet in both compilers.

- Port synthesized default value constructors, namespace-member containers and
  delegate types to Raven using intrinsic type services. Preserve lazy Unit lookup,
  delegate signatures and target-specific documentation identities; namespace
  containers now carry the identity policy explicitly instead of Compilation.

- Port synthesized Program, Main, MainAsync and entry-point bridge symbols to Raven
  through EntryPointServices. Correct the implicit Program symbol to expose the
  consistent static-class shape (static, abstract and closed) in both compilers.

- Run class field and stored-property initializers before base constructors, matching
  C# semantics and making derived values visible to base-constructor virtual calls.
  Apply the same ordering to the portable constructor plan used by neoCLR.

- Port entry-point signature analysis to Raven behind explicit services, keeping
  .NET startup bridges and target-owned startup distinct. Reject multidimensional
  String-array entry-point parameters; only rank-one `string[]` is supported.

- Port union case lookup and generic projection to Raven. Honor declared cases
  and canonical-definition fallback through the shared union-symbol API rather
  than PE-specific checks; annotate failed lookup outputs as nullable.

- Port source and constructed macro declarations and their synthesized nominal
  owner to Raven, using existing declaration services and preserving parameter
  roles, invocation ordinals, attached targets and generated visitor dispatch.

- Port the alias-symbol family to Raven. Fix aliases losing logical-module
  identity, field ref-kind/association, method association and property definition,
  index-parameter, mutability and extension/interface metadata in both compilers.

- Port native Self method/property adapters to Raven using the existing runtime
  Self services contract, with shared tests for substitution, parameter metadata
  and accessor caching. Preserve default .NET behavior and nullable ownership.

- Port null and unit symbols to Raven behind an internal intrinsic-type service
  contract. Preserve .NET defaults, target-owned unit resolution, lazy lookup and
  symbol identity, with shared C# contracts for both implementations.

- Port error recovery symbols and the invalid-tuple metadata marker to Raven,
  retaining symbol identity and recovery behavior. Remove their unused Compilation
  dependency in both source implementations and cover them with shared C# tests.

- Port synthesized and constructed extension-property symbols to Raven with
  shared C# tests. Constructed properties retain the original definition,
  documentation provider and declared recovery type.
- Fix nullable numeric relational comparisons: mixed nullable/non-nullable
  operands bind, paired nullable operands return `bool`, and .NET execution
  returns false when either operand is null. Preserve operand evaluation order,
  numeric promotion, unsigned comparisons, decimal operators and NaN behavior.

- Port the standard framework-projection catalog loader and lookup layer to Raven,
  embedding the same catalog JSON as the C# compiler. Keep concrete Compilation/PE
  adapters separate from shared service-based lookup and resolution. Annotate
  unsuccessful descriptor lookup as nullable in both implementations.

- Raven projects now emit raw `EmbeddedResource` items on .NET, honoring evaluated
  conditions, `LogicalName`, `ManifestResourceName`, `Link`, and `Access` metadata.
  Resource content and metadata changes invalidate incremental builds. Invalid
  access, duplicate names and unsupported `.resx` inputs are reported instead of
  silently dropping items. Compilation-option snapshot updates preserve resource
  and generated-files settings; driver resource I/O failures preserve previous outputs.
  Native neoCLR project emission forwards resource requests
  to the backend's explicit unsupported-resource diagnostic.

- Add managed manifest-resource emission through `EmitOptions.WithManifestResources`
  (.NET only), with lazy `ResourceDescription` stream providers in C# and Raven.
  Preserve payloads through PE/core-reference rewriting and PDB emission. Native
  neoCLR backends explicitly reject resources until native metadata/loader support
  exists.

- Port framework projection resolution to Raven behind explicit type-lookup and
  signature-validation services, retaining bridge-ID checks, generic construction,
  failure reporting and projected adapter identity with shared C# tests.

- Port framework projection signature formatting to Raven and fix signature
  identity for nested generic types and rank-one non-vector arrays in both
  implementations. Preserve nested names/argument ownership and distinguish
  `T[*]` from `T[]` during exact catalog matching.

- Port framework projection catalog reading and data models to Raven, preserving
  JSON deserialization, duplicate-ID filtering, record semantics and caller-owned
  stream lifetime with shared C# tests against both implementations.

- Port extension-receiver lookup and projected method symbols to Raven, sharing
  method classification with existing C# extension properties and verifying
  provider precedence, generic receiver mapping and projection metadata.

- Port extension-receiver type substitution to Raven. Fix recursive substitution
  through unions, intersections, tuples and structural functions in both sources,
  and preserve nullable ABI projections when substituting an underlying type.

- Port expression-dependent constant conversion classification to Raven, keeping
  compilation/binder policy behind an explicit service contract and preserving
  ordinary conversion behavior with shared C# parity tests.

- Port numeric constant evaluation to Raven with shared C# parity tests. Fix
  character constant conversions in both implementations, including checked
  overflow diagnostics and unchecked unsigned 16-bit wrapping.

- Port the overload resolution pipeline to Raven, including candidate enumeration,
  inference/applicability coordination, constraint-failure tracking and logging,
  with shared C# tests against both implementations.

- Port overload candidate selection to Raven and fix declaration-order-dependent
  ambiguity loss. Compare the remaining candidate set after priority filtering;
  replacing one provisional best candidate no longer discards other tied methods.

- Port overload argument evaluation to Raven with shared conversion/scoring,
  by-reference storage and callback compatibility tests. Keep expression conversion
  context and unit/void runtime policy behind explicit services.

- Port overload applicability orchestration to Raven, preserving argument mapping,
  defaults, parameter-collection expansion and scoring behind explicit evaluation
  services, with shared C# parity coverage.

- Port method-group and async-delegate compatibility to Raven. Require invariant
  by-reference storage types for method references and share signature validation
  with binding. Honor concrete async callback return shapes, including
  `ValueTask`/`ValueTask<T>`, during applicability, binding and replay.

- Port overload specificity to Raven behind explicit conversion and target-policy
  services. Compare every argument occurrence even when bound expressions are
  reused; recognize framework delegate/span/collection types by namespace
  identity, restoring array inference for read-only collection interfaces.

- Reject lambda-to-expression-tree conversions for unrelated types named
  `Expression<T>`; share framework expression-type recognition across binding,
  conversions, overload resolution, semantic queries and lowering, and port it
  to Raven.

- Port generic method inference orchestration to Raven, preserving receiver
  inference, partial explicit type arguments, constraints and cancellation.

- Fix false missing-return diagnostics for discarded `if` and `if let` branches
  inside match arms, preserving explicit returns through synthetic unit tails.

- Fix null-coalescing assignment on nullable `ref`/`out` value parameters so its
  null guard reads the stored value once instead of generating invalid code.

- Port method-group inference and candidate argument construction to Raven behind
  scoped services, preserving candidate rollback, ref kinds and existing bounds.

- Port params argument inference and collection-element recognition to Raven,
  preserving speculative bounds, collection-expression inference and spreads.
  Fix enumerable metadata fallback recognition to use namespace identity instead
  of the default short display name.

- Port selected-callback type inference to Raven, retaining exact parameter
  evidence, async result normalization and provisional-return fallback.

- Port async-return utilities and bound-body return collection to Raven behind
  shared symbol services, preserving task shapes and runtime generator capability checks.

- Preserve adjacent from-end index syntax during normalization in both compilers;
  `^1` no longer becomes the invalid `^ 1`. Binary XOR spacing is unchanged.

- Port generic receiver-based method construction to Raven using the shared
  inference services, preserving original-method identity and failure behavior.

- Port overload conversion ranking and descriptions to Raven; include interfaces
  inherited through class bases in inheritance-distance comparisons in both compilers.

- Port overload-priority lookup to Raven, preserving source/metadata precedence,
  provider fallbacks and least-derived override behavior.

- Port runtime Self helpers behind target-owned services and preserve fixed array
  lengths during Self substitution in both compiler implementations.

- Port method-constraint validation to Raven behind runtime constraint services,
  retaining binder-owned lazy resolution and existing neoCLR Self policy.

- Port recursive type-inference matching behind shared conversion and special-type
  services; fix a null-definition crash when comparing named parameters with arrays
  in both implementations.

- Preserve whitespace before keyword-led prefix operators during normalization,
  preventing `if !condition` from becoming macro-like `if!condition` in both compilers.

- Port inference type normalization and substitution to Raven, preserving
  constraint reconstruction fallback and making failed lookup nullability explicit.

- Port structural function symbols to Raven, preserving Invoke signatures and
  substitution while sharing declaration services with the C# implementation.

- Extract and port overload signature comparison to Raven, preserving generic
  specificity and using the shared structural-function identity contract.

- Port overload-resolution results and constraint-failure data to Raven, retaining
  the result's readonly-struct shape and existing success/ambiguity semantics.

- Use positional primary constructors for BoundArgument in C# and Raven, with
  matching deconstruction and immutable-copy behavior. Internal named callers
  now use the promoted member names.

- Extract and port overload argument mapping to Raven, preserving named,
  optional, extension-receiver and variadic placement. Give BoundArgument
  explicit readonly record-struct value semantics in both implementations.

- Port overload-resolution log records and the text logger to Raven, preserving
  diagnostic formatting, synchronized writes and explicit writer ownership.

- Port per-candidate type-inference bounds to Raven behind conversion services,
  preserving lower/upper/exact evidence, nullable annotation precedence and
  independent speculative copies.

- Port lazy method-parameter queries and provider-backed conversion scoring to
  Raven, preserving unavailable-provider results and avoiding eager signature
  materialization.

- Port scoped-resource disposal matching and invocation construction to Raven
  behind runtime-contract and type-lookup services, preserving ordinary .NET
  disposal and configured protocol behavior.

- Port awaitable-pattern discovery to Raven, preserving member selection,
  accessibility filtering and failure details. Give its immutable discovery
  result explicit record-struct value semantics in both implementations.

- Port match exhaustiveness evaluation to Raven, preserving finite-domain,
  union, nullable, enum and closed-hierarchy coverage behind shared conversion
  services. Recognize semantic null types through their type-kind contract in
  both compiler implementations.

- Bind discarded trailing conditionals in statement blocks for their effects,
  including partial `else if let` branches inside match arms. Preserve the
  intrinsic invocation type returned by semantic-model queries.

- Port deconstruction and property bound patterns, their subpattern value record,
  and match-case display to Raven, preserving capture order, closed-hierarchy
  membership and C# symbol equality semantics.

- Port numeric pattern coverage to Raven and isolate exhaustiveness evaluation
  behind canonical-null-type and conversion services. Numeric fallback now
  recognizes a later catch-all with a guaranteed-true guard, including after
  ranges whose endpoints are runtime values.

- Port nested union-pattern coverage and composite case/positional bound nodes
  to Raven, preserving finite-domain limits, collective coverage, closed bound
  hierarchies and ordered capture traversal with shared C# parity tests.

- Bind trailing iterator `match` statements as control flow rather than implicit
  returns of the enumerable, including when the first `yield` is inside an arm.
- Preserve collection-builder contextual typing for constructor arguments when
  a generated record copy constructor is also a candidate, including spread
  collections passed to `ImmutableArray` record properties.

- Port compact macro-declaration lowering and source replacement to Raven,
  preserving parameter metadata, capabilities, expansion contributions and
  syntax-tree settings behind the shared declared-symbol service contract.

- Port method-shaped macro lowering to Raven behind a declared-symbol service
  contract. Remove the authored `Expand` method by syntax identity when replacing
  it with the executor entry point, avoiding duplicate methods from fresh wrappers.

- Preserve nested block-expression values inside lambdas, including prefix and
  postfix increment results used by conditional expressions.

- Keep constructor-injected macro contract implementations in ordinary runtime
  source instead of automatically moving them into the local macro partition.
  Automatic candidates need an implicit or declared parameterless constructor;
  explicit `[LocalMacro]` helpers retain their existing partition behavior.

- Extract and port macro-lowering syntax helpers to Raven, preserving generated
  names, capability forwarders, attributes and expansion-contribution rewriting.
  Semantic lowering remains in the maintained C# entry point for the next slice.

- Port macro signature-help routing, parameter normalization and active-argument
  selection to Raven behind host contracts for macro resolution and constructed
  local parameter bindings. Preserve named arguments and generic display text.

- Port embedded-language projection lookup to Raven behind explicit host services
  for syntax snapshots and fragment parser contexts. Preserve authored offsets,
  nested lookup, provider validation, cancellation and optional failure isolation.

- Emit synthesized nullable-value null literals using their declared storage type
  when no conversion type is present, preventing invalid CLI code in lifted
  struct equality guards discovered during the macro token-info port.

- Port macro token-information processing to Raven behind tooling services for
  fragment lookup and symbol creation. Contributed token snapshots now honor
  cancellation before returning, matching streamed-token behavior in both sources.

- Port macro completion routing and result normalization to Raven behind tooling
  host services. Preserve body-relative coordinates, provider ownership, ordering,
  deduplication, cancellation and failure isolation. Port `CompletionItem` as an
  open record class, retaining its C# copy, equality and inheritance contracts.

- Port macro fragment-region discovery to Raven behind explicit tooling host
  services, preserving provider precedence, ordering, failure isolation and
  cancellation behavior.

- Support bare `throw` in catch bodies, preserving the caught exception and its
  stack, including suspending async handlers and finally blocks. Reject invalid contexts with
  `RAV1029`; expose a nullable syntax/operation operand for rethrow. Keep the
  C# and Raven parser and bound-node sources aligned.
- Resolve state-machine attribute constructors within their metadata context,
  avoiding reflection-context mismatch failures for async compilation.

- Fix .NET emission of relational patterns over source-defined enums, including
  nullable enum inputs, by mapping comparer members while source types are still
  under construction.

- Port macro expansion execution and syntax contextualization behind host services.
  Fix statement and namespace-member recognition to use immutable syntax identity
  and position instead of red-node reference equality, in both compiler sources.

- Port macro semantic validation behind explicit resolution services, preserving
  target, carrier, body, argument and local-resolution diagnostics. Unsupported
  expression-header arguments now report their source location safely when no
  parenthesized argument list exists, in both compiler sources.

- Accept integer constant zero as an implicit enum conversion, including nullable
  enum destinations, method arguments and enum operators. Preserve rejection of
  nonconstant integers, nonzero integers and floating-point zero. The conversion
  and binding rules are shared by .NET and neoCLR target policies. Recognize
  predefined native-integer operators in both compiler sources and emit folded
  native-integer constants through the .NET and portable backends.

- Port macro registration, visibility and name resolution to Raven using syntax
  tree inputs. Compilation wrappers and symbol synthesis remain in the C# host
  partial; failed symbol lookup now has an explicitly nullable output contract.

- Port `MacroReference` loading, snapshots and caching to Raven. Fix stale plugin
  images after atomic file replacement by loading current bytes in both sources;
  explicitly listed dependency changes also create fresh loaded images. Provider
  `Assembly.Location` is now empty for file references; `MacroReference.Display`
  retains the original path. Missing image dependencies now report missing
  assemblies instead of an uninitialized-array null-reference failure.

- Extract and port macro export discovery and provider creation to Raven,
  retaining manifest validation and constructor-failure details. Correct loader
  errors/docs to reflect existing support for non-public parameterless constructors.

- Port compiler-owned macro definition classification and normalized descriptor
  construction to Raven, preserving carrier precedence and parameter contracts.

- Port macro parameter-role classification to Raven, preserving reflection and
  symbol rules, context kinds and lowered type names. Compilation-dependent
  known-type lookup remains in the C# host partial with explicit nullable output.

- Port the method macro executor adapter to Raven, retaining compiled invokers,
  argument conversion/defaults, injected inputs and expansion result handling.

- Include normal-form `params` arguments when comparing overload specificity
  and preserve better conversion targets over inheritance distance. Derived arrays now select an
  applicable normal-form array overload over its enumerable alternative,
  including `Expression.Call` with nullable `params` metadata.

- Port method-based macro discovery and parameter classification to Raven.
  Failed method lookup now explicitly exposes a nullable output annotated with
  `NotNullWhen(true)` in both sources, preserving its existing runtime behavior.

- Port the erased macro executor contract and execution context to Raven,
  preserving metadata defaults, argument selection, conversions and context casts.

- Port freestanding macro contexts to Raven, preserving invocation carriers,
  diagnostics and observed file dependencies. Attached and freestanding C# host
  constructors now share the real semantic argument adapter.

- Port attached macro context syntax, arguments and diagnostics to Raven behind
  argument services, retaining the C# public constructor and real semantic host.

- Port local macro syntax classification and source partitioning to Raven,
  preserving transitive helper selection, namespace envelopes and source offsets.

- Port macro signature-help snapshots to Raven. **Breaking API behavior:**
  `MacroSignatureHelp` and `MacroSignatureParameter` are now sealed record classes
  in both sources, retaining internal constructors and getter-only properties.

- Prefer an already-declared source type over its bootstrap metadata counterpart
  during imported type lookup, including early declaration completion. This fixes
  false generic-arity errors when source and referenced assemblies share types.

- Port macro declaration attributes and definition descriptors to Raven.
  **Breaking API behavior:** `MacroDefinitionDescriptor` is now a sealed record
  class in both sources, retaining getter-only properties and its internal
  constructor. Equality uses the stored definition and immutable-array values.

- Port compiler-plugin assembly metadata discovery to Raven, preserving marker
  matching, assembly/reference identities and empty results for unreadable images.

- Port macro argument validation and value conversion to Raven, preserving
  positional/named argument diagnostics, optional arguments, typed-expression
  constraints, syntax identity and invariant-culture constant conversions.

- Port macro parameter descriptors, type-name formatting and expression-facade
  reflection to Raven. **Breaking API behavior:** `MacroParameterDescriptor` is
  now a sealed record class in both sources, with value equality over its stored
  fields and the existing internal constructor and getter-only properties.

- Port macro input snapshot lookup to Raven. **Breaking API behavior:**
  `MacroInputSnapshot` is now a sealed record class in both sources, retaining
  getter-only properties and the stored immutable arrays' equality semantics.
  Token/fragment boundaries and most-specific-region ordering are unchanged.

- Port macro editor provider contracts and the completion-item record to Raven,
  preserving authored body coordinates, optional results and init-only metadata.

- Port the base macro-definition contract and carrier/body enums to Raven,
  preserving default identity naming, expression compatibility and enum values.

- Resolve object members such as `GetType()` and `ToString()` in default
  interface bodies through the same lookup used for explicit receivers.

- Port macro execution argument/result wrappers to Raven. **Breaking API behavior:**
  both wrappers are now sealed record classes in C# and Raven. Equality retains
  identity semantics for the wrapped mutable objects; constructor visibility,
  getter-only properties and null-result normalization are unchanged.

- Port macro executor parameter metadata, attributes and weak-cache reflection
  helpers to Raven. **Breaking API behavior:** `MacroExecutorParameter` is now
  a sealed record class in both sources, with value equality over its normalized
  immutable fields; constructor and getter-only property shapes are preserved.

- Port macro expansion results, their cache entry and the contribution builder
  to Raven, preserving mutable result objects, ordered snapshots, node/member
  selection and file-dependency invalidation.

- Port macro syntax inspection and literal construction to Raven. In both
  compiler sources, `MacroSyntax.StringLiteral` now escapes dollar signs so
  generated text containing `$name` or `${expression}` stays a literal when
  reparsed instead of becoming interpolation.

- Ignore explicit interface implementations when selecting class property or
  indexer override targets, preventing declaration-order-dependent rejection
  of a same-name virtual property override.

- Port token-tree macro context parsing, projections, origin mapping, diagnostics,
  token metadata and fragment semantic requests to Raven. An internal semantic
  service contract preserves the C# host constructors and public host properties.

- Preserve value receivers when a property, field, parameter or local shares a
  namespace name. Qualified type lookup no longer turns such property chains
  into type receivers and emits invalid conditional-access code.

- Resolve imported types by matching generic arity when a same-name declaration
  has a different arity, including constructor calls and static receivers.
  Preserve same-arity shadowing and ambiguous-import diagnostics.

- Allow public classes, structs and records to implement less-visible interfaces,
  matching C# accessibility rules. Interface inheritance and class base types
  retain their accessibility checks.

- Port the macro token-stream wrapper to Raven behind an internal fragment-parser
  contract, retaining context-owned parsing and cursor advancement.

- Port sequence element inference to Raven and match canonical sequence interface
  identities instead of simple names. Unrelated `IEnumerable<T>`/`IAsyncEnumerable<T>`
  types no longer supply spurious element types to macro fragments and completion.
  Explicit runtime iteration contracts select their own nominal interfaces.

- Port macro argument value/type evaluation to Raven behind an internal semantic
  service contract. Preserve public SemanticModel constructors and lazy evaluation;
  parameter validation now requests constraint resolution and conversions through
  the same compiler-owned contract.

- Port the constant evaluator to Raven. Floating-point constants outside decimal's
  representable range (including NaN and infinity) now fail conversion without
  throwing from the binder, in both compiler sources.
- Keep type-pattern captures on the same line as their type. A following member's
  modifier is no longer consumed as a capture after an expression-bodied member.

- Port macro fragment/editor payloads and classification enums to Raven.
  **Breaking API behavior:** `MacroFragmentLocal`, `MacroFragmentRegion`,
  `MacroFragmentSemanticInfo`, `MacroFragmentInferredTypeAnnotation`,
  `MacroEmbeddedLanguageProjection` and `MacroTokenInfo` are sealed record classes
  in both sources, retaining constructors and getter-only properties.

- Resolve multi-segment namespace qualifiers before nested-type probing, avoiding
  premature explicit-interface diagnostics during recursive partial-class base binding.

- Port freestanding macro invocation projections and macro file-input tracking to
  Raven, preserving carrier selection, dependency snapshots and read-result value semantics.

- Track `out` assignments across returning `match` and `if` expression branches,
  including guards and forwarded calls. Reject branches that can return without
  assigning the parameter; throwing branches do not require assignment.

- Port macro token-input providers and the Raven lexer-backed token cursor.
  **Breaking API behavior:** `MacroKeyword` and `MacroTokenStreamContext` are sealed
  record classes in both sources, retaining their validation and stored properties.

- Port macro context diagnostics, unique names and authored source-origin mapping
  to Raven. **Breaking API behavior:** `MacroSyntaxParseResult<TSyntax>` is now a
  sealed record class in both sources, with stored-field equality and its existing
  constructor and getter-only properties.

- Preserve captured values returned from block expressions on .NET; the block-result
  optimization no longer reads an uninitialized local slot instead of its closure field.

- Preserve contextual return types through parentheses, including nullable-value
  lambda branches that previously reported invalid null conversions.

- Port macro token-stream and value-object foundations to Raven. **Breaking API
  behavior:** `MacroExpansionDiagnostic` and `Macros.ExpressionSyntax<T>` are
  sealed records in both sources, comparing their stored payloads by value while
  retaining their existing constructors and getter-only properties.

- Port macro naming and synthesized macro implementation types to Raven, using
  declaration services for canonical base-type lookup.

- Port closure-frame construction to Raven and use declaration services for
  canonical base-type lookup, preserving naming and generic constraints. Validate
  missing owner context explicitly in both sources.

- Preserve override identity and base-reference dispatch for expression-bodied
  indexer getters, including nonvirtual/final base-member validation.

- Diagnose ineffective `open` modifiers on methods, properties, indexers and
  events; overridable members use `virtual`. Applies to both target selections.

- Port namespace traversal and source-namespace lookup to Raven, preserving lazy
  type-only discovery and explicitly annotating nullable receivers in both sources.

- Port source union, case and companion symbols to Raven with shared C# contracts.
  Correct virtual-member modifiers in the Raven named-type port so derived union
  symbols preserve C# override behavior.

- Port source methods, lambdas, local-function capture analysis and synthesized
  async/iterator state-machine types to Raven. Preserve declaration-owned runtime
  policy and capture publication; give state-machine data structs explicit record
  value semantics in both maintained sources.

- Exclude explicit interface implementations from unqualified class-member
  lookup, preventing same-named forwarding properties from binding recursively.

- Diagnose missing commas in tuple types and preserve their syntax list during
  recovery, preventing crashes in subsequent type binding in both compilers.

- Isolate state-machine type factories and configured async policy behind a
  shared service contract in preparation for the Raven source-method port.

- Port async-iterator cancellation selection to Raven and use the existing
  attribute/type lookup contract instead of a concrete compilation dependency.

- Port source named types and their array-provider implementation to Raven,
  retaining declaration completion, member identity, generic construction,
  interface caches, record facts and closed-hierarchy state.

- Allow ordinary and explicit interface properties with the same simple name,
  and explicit properties for different interfaces, without false duplicate
  diagnostics. Repeated qualified identities remain errors.

- Isolate source-type completion and runtime projections behind declaration
  services, preparing source named types for the Raven port. Annotate absent
  base types and preserve signature-placeholder replacement through a contract.

- Fix Raven syntax-reflection lazy getters to return cached values after
  assignment, restoring C# parity for property groups and slot counts.

- Route source-method return attributes through declaration services and port
  their selection and validation to Raven without changing target behavior.

- Port constructed named types, methods and substituted member wrappers to Raven,
  preserving generic substitution, nested ownership and declaration-aware caches.

- Fix whitespace normalization of property patterns, interpolated strings and
  `out _`; avoid repeated ancestor scans when formatting large types. Apply the
  fixes to both compiler sources.

- Port callable return projections to Raven and expose callable reconstruction
  through an internal substitution contract, preserving existing signatures.

- Port generic substitution rules to Raven, preserving tuple/composition
  normalization, owner equivalence and containing-type substitutions. Keep nested
  type construction in its factory and annotate failed substitution lookups.

- Port nominal tuple projection and nested tuple storage layout to Raven. Remove
  the projection's unused PE-import inheritance and annotate its optional owner.

- Port structural tuple symbols to Raven, retaining native shape, named element
  aliases, ownership and visitor contracts.

- Port structural union and intersection type construction to Raven, preserving
  normalization, nominal bounds and member lookup contracts.

- Decouple constructed-type cache policy and extension facts from concrete source
  symbol classes while preserving live union and union-case member lookup.

- Port substituted named-type parameters to Raven. Fix arbitrary-sized interface
  caches and reference-type classification after class-constraint substitution
  in both implementations.

- Diagnose unit-valued null-coalescing assignments in value-returning arrow bodies
  instead of emitting a method that falls through to a runtime exception.

- Port source assemblies, modules and namespaces behind compilation-owned services.
  Avoid repeated enumeration when resolving a referenced metadata type.

- Port merged namespace symbols to Raven, preserving member grouping, parent
  inference, documentation merging, extension lookup and generated visitor dispatch.

- Port module namespace resolution and source-first type selection to Raven,
  preserving module ownership, arity preference and ambiguity behavior.

- Port source type parameters and reference-type constraint traversal to Raven,
  preserving compilation-owned target policy for synthetic function members.

- Port source fields, properties and events to Raven. Fix event visitor dispatch,
  stale synthesized attribute caches and DebuggerBrowsable enum constant classification
  in both maintained implementations.

- Port source locals, function-value locals, parameters and labels to Raven,
  preserving ref-safety inference, default values and generated visitor dispatch.

- Port SourceSymbol attribute/documentation lifecycle to Raven behind internal
  compilation-owned declaration services, retaining caches and deferred source-core behavior.

- Exclude abstract symbol families across partial declarations from generated
  concrete visitor dispatch, for both C# and Raven output.

- Port source attribute declaration selection and ownership filtering to Raven,
  keeping concrete source classification and binding/cache ownership in SourceSymbol.

- Preserve multiline fluent member-access chains in match-arm expressions while
  distinguishing new dot-prefixed patterns and guarded arms.

- Port general attribute-usage validation to Raven behind compilation-owned
  declaration/attribute services, retaining shared C# contract coverage.

- Distinguish readonly receivers from readonly returned references when assigning
  through indexers: permit writable `Span<T>`/readonly-struct ref indexers and
  reject custom `ref readonly` indexers using return-value metadata.

- Fix `nameof(Type.InstanceMember)` lookup, including imported, qualified, generic
  and inherited members, while preserving accessibility and runtime access rules.

- Port caller-information attribute validation to Raven behind compilation-owned
  type, conversion and bound-attribute services, preserving diagnostic behavior.

- Port conditional attribute inheritance, omission and declaration checks to Raven,
  using an internal resolved-override contract instead of a concrete source-method dependency.

- Fix invalid emitted programs for list patterns over value-type collections
  such as `ImmutableArray<T>`, including nested property captures, iterator
  bodies and whole-value captures. Preserve the original struct value and use
  the appropriate interface or value receiver for count/indexer access. Both
  parsers also accept whole-pattern captures in `let ... else` declarations.

- Fix reflected attribute import in both compilers: select constructors by their
  declared metadata parameter types rather than arity, and preserve enum constant
  kind for scalar, array and named arguments, including UInt64-backed values.

- Port reflected attribute import to Raven behind an internal type-resolution
  contract, keeping reflection metadata ownership in `ReflectionTypeLoader`.

- Fix attribute bitwise constant folding in both compiler implementations:
  retain Boolean and declared integral/enum storage types and handle UInt64
  high-bit values without overflowing an Int64 conversion.

- Port attribute-data construction and constant extraction to Raven, retaining
  shared tests for arrays, conversions, enum fields, bitwise folding and named arguments.

- Port source documentation collection and merging to Raven with shared C#
  coverage; explicitly annotate its existing nullable syntax input in both versions.

- **Breaking API behavior:** `ExtensionInvocationLoweringTrace` is now a sealed
  record class with standard stored-member equality. Its positional primary
  constructor uses PascalCase parameter names and init-only properties, adding
  deconstruction support. Port lowering trace entries,
  the sink and concurrent log to Raven; use primary constructors for the log in
  both implementations while retaining its existing overloads.

- Port the ordered Release optimization pipeline to Raven behind an internal
  source-assembly policy/type-provider contract, preserving Debug behavior and
  the existing pattern, Boolean and control-flow pass order.

- Port local branch optimization to Raven with shared C# contracts for label
  identity, condition preservation and block metadata. It remains outside the
  Release pipeline pending scope-exit disposal analysis.

- Port conditional-call rewriting to Raven, retaining early omission of receiver
  and argument effects and sharing C# contracts with the bootstrap implementation.

- Port element-type lookup to Raven and use array/by-reference type contracts
  in both implementations, preserving immediate element identity and explicit
  nullable input behavior.

- Preserve field-only property storage through constructed/nested type wrappers,
  including substituted generic field types for reads and writes.

- Register deeply nested source types before CLI emission, fixing missing member
  builders for helpers nested inside other helper classes.

- Port the existing block-local unreachable-code optimizer to Raven with shared
  C# coverage for transfers, source labels and retained block metadata. It remains
  outside the Release pipeline pending resumable-entry analysis.

- Port Boolean expression optimization to Raven, sharing the existing canonical
  type-provider contract and C# parity tests for short-circuit evaluation rules,
  literal comparisons and recursive rewriting.

- Complete partial base-type headers before override validation, preserving
  each part's imports and primary-constructor base initialization.

- Resolve qualified `nameof` operands through local/parameter receivers and
  retain constructor-initializer scope for semantic-model queries.

- Port the pattern optimizer and constant-pattern representation to Raven with
  shared C# coverage for recursive simplification, constant extraction, retained
  designators and guarded alternative evaluation.

- Port the control-flow optimizer to Raven with shared C# contracts for literal
  branch folding, conservative condition handling and scopeless empty statements.

- Preserve a single-value body after a type test in conditional/loop headers,
  rather than recovering it as a property pattern with a missing colon.

- Preserve block scope metadata during implicit-return rewriting. Port the helper
  to Raven and annotate its intentionally absent candidate output in both sources.

- Fix generic iterator emission by giving synthesized states their own type
  parameters and constraints, constructing them with caller arguments, and
  mapping generic references during state-body emission.

- Generate Raven bound-tree rewriters from the shared node models while retaining
  C# output. Port handwritten traversal and symbol rewriting with the same
  identity, lazy enumeration and null-slot behavior.

- Fix bound-tree symbol-list rewriting for iterator inputs of unknown length:
  preserve null slots and single enumeration without requiring builder capacity
  to equal the final count.

- Port bound-node control-flow facts and legacy CLI terminal-fault recognition to
  Raven. Make absent assignment operands explicit in both helper signatures,
  preserving shared evaluation and target policy.

- Isolate legacy neoCLR CLI namespace-function ownership behind an internal
  provider contract, preserving exact runtime marker and terminal-fault rules.

- Separate bound-node construction from concrete compilation behind an internal
  type-provider contract. Annotate intentional null literal values and absent
  static-property assignment operands consistently in C# and Raven.

- Require method-level extension metadata instead of treating all static methods
  in an extension container as extensions. Count explicit receiver arguments in
  static extension calls, preserving overload selection and lambda inference for
  APIs such as `ImmutableArray.CreateRange` and `Enumerable.Select`.

- Separate bound-function delegate compatibility from concrete compilation services
  through matching internal C# and Raven contracts, preserving conversion and
  array-construction behavior.

- Give literal type wrappers explicit value equality and nullable constant metadata,
  and separate their construction from compiler/source-declaration state.

- Stabilize by-reference type wrappers: allow detached elements, validate null
  inputs, avoid recursive visitor dispatch, and align value equality and hashing.

- Format bound invocations of methods without a containing type without throwing.

- Keep nullable use-site symbols independent of source-declaration binding,
  preserving ownership, nullable ABI projection, and metadata attribute behavior.

- Preserve parenthesized bitwise union/intersection expressions before newlines;
  do not interpret the following statement as a composite-type cast operand.

- Make binary operator lookup consume literal and nullable representation contracts
  and recognize error types by kind, preserving concrete compiler-symbol behavior.

- Isolate binary operator lookup from concrete Compilation services, preserving
  conversion classification, nullable construction, and target-owned runtime Self projection.

- Honor MSBuild documentation opt-outs through compiler-driver project re-evaluation.
  Add `rvnc --no-docs` and track the setting for incremental builds.

- Visit `with` expression receivers and assignment values during bound-tree
  traversal, including assignment nodes visited as roots.

- Validate default method-group candidates and null delegate-creation inputs
  before reading their state.

- Include stack-allocation count expressions in bound-tree traversal so
  analyses see the expressions that determine allocation size.

- Annotate the missing left receiver of static bound field assignments as
  nullable and make assignment traversal respect that shared contract.

- Preserve bound-tree traversal through initializer roots, lock bodies, and catch
  patterns and guards. Validate pointer member receivers before dereferencing them.

- Isolate built-in unary operator type resolution behind an internal provider
  contract implemented by Compilation, preserving target-owned canonical types
  and existing lookup behavior for the Raven port.

- Generate Raven concrete-symbol visitor partials from the same symbol model as
  C#, with explicit symbol selection and isolated output ownership.

- Annotate optional pointer-type assembly and module owners as nullable, matching
  the referenced element type and the shared symbol contract.

- Visit address storage and fixed local address initializers during bound-tree
  traversal without duplicating shared receivers. Annotate optional address-type
  assembly and module owners as nullable.

- Separate internal symbol member registration from concrete source and PE
  containers, preserving constructor timing and container-owned member policies.

- Port the complete type-normalization and common-type inference helper to Raven,
  retaining nominal/interface, nullable, diagnostic and generic union behavior.

- Fix .NET nested-lambda captures of outer lambda parameters and locals: use a
  separate frame per invocation, preserve enclosing environments and generic
  parameter mappings, and retain independent values in returned closures.

- Separate declaration-owned union type-parameter mappings from concrete source
  symbols and port union argument projection to Raven with shared contract tests.

- Fix malformed generic-declaration recovery in both compiler sources: invalid
  tokens retain missing parameter nodes and skipped trivia, preserving separated
  list shape and source text and preventing declaration-binding crashes.

- Port union/case discovery and diagnostic naming to Raven with shared C#
  contract coverage, separating interface-based helpers from carrier construction.

- **Breaking:** Remove the `I` prefix from operation interfaces (`IOperation` →
  `Operation`, `IArgumentOperation` → `ArgumentOperation`). Concrete operation
  classes use the `Implementation` suffix and abstract bases use `Base`.

- Import framework types in generated Raven bound-node files so delegate
  parameters such as `Func<T>` resolve in update signatures.

- Generate bound-node updates from primary-constructor state in both C# and
  Raven, ignoring longer convenience constructors. Raven bound-node output also
  imports syntax types needed by initializer update signatures.

- Preserve nonvirtual dispatch for explicit base property and indexer access,
  including compound assignments and increments. This prevents overriding
  getters that read their base property from recursively calling themselves.

- Preserve all child operands when walking nullable-value, base, array-allocation,
  index, range and dereference bound expressions. Annotate the shared bound
  expression type as nullable for namespace expressions that have no value type.

- Allow defensive conditional access on non-nullable reference types, preserving
  nullable results and short-circuit evaluation. Non-nullable value types still
  require ordinary access.

- Close the compiler-owned bound-node families in C# and Raven, with final leaves
  and generated direct-child permits in the Raven port. Visitors and walkers
  remain extensible; .NET remains the default target.

- Preserve explicit sealed-hierarchy permits across partial declarations and
  validate cross-file children after their inheritance shapes are resolved.
  Symbol queries and diagnostics now agree regardless of source-file order.

- Generate Raven bound-node updates with generic collection types in scope.
  Annotate the bound-block constructor's existing null-to-empty input contract
  explicitly in both compiler implementations.

- Include both operands' variable bindings when inspecting a bound `and` pattern.
  Bound-tree walkers also visit range endpoints, guards and nested union-member
  patterns when entered through an expression.

- Dispatch bound discard patterns and discard designators to their typed visitor
  overrides through both `Visit` and `Accept`.

- Prefer a declared enum member such as `.Equals` over an inherited static
  method of the same name in target-typed member access and match patterns.

- Recognize integral `!= value` patterns during exhaustiveness checks. A match
  with `!= 0` and `0` covers the full integer domain.

- Report closed upper bounds with `..=` in missing numeric match cases and
  escape character endpoints that would otherwise produce invalid source.
- Give match exhaustiveness results and options typed value equality. Results
  compare the flags and the ordered text of the missing cases.

- Check numeric match exhaustiveness across the full signed and unsigned 64-bit
  domains. Strict comparisons at an endpoint no longer wrap around.

- Preserve constructed type arguments for concrete sealed roots and cases reached
  through intermediate base types or interfaces during pattern coverage analysis.

- Treat an uninitialized permitted-subtype list as empty during sealed case lookup.

- Stop following cyclic type aliases when checking pattern compatibility and exhaustiveness.

- Follow forwarded type-parameter bounds and compatible interface variance
  when checking a named generic constraint.

- Stop revisiting cyclic type-parameter bounds during interface implementation
  queries and continue checking the remaining constraints.

- Terminate inheritance queries on repeated base types and cyclic type-parameter
  constraints while continuing to check independent bounds.

- Forward enclosing variables through calls and delegate conversions between
  local functions. On .NET, nested functions preserve per-call captured storage
  and can use type parameters declared by enclosing methods.

- Parse an exception filter immediately following an untyped `catch`, as in
  `catch when enabled { ... }`.

- Preserve writes through `ref` and `out` to locals captured by .NET closures.

- Resolve a compatible array passed to a generic collector in normal form, including
  nullable array parameters imported from .NET.

- Load .NET metadata references from relative paths, including references created
  from PE bytes and written to a caller-supplied path.

- Preserve logical element names across .NET tuple imports and exports, including
  wide tuples, nested generic signatures and property or event metadata. Report
  unusable name lists when the affected member is referenced.

- Resolve completion-only callbacks such as `Task.Run(() => { state.Value = 42 })`
  using the target's unit return convention when both callback signatures
  otherwise match.

- Construct range endpoints against the supplied .NET reference assemblies, including inclusive and from-end indices.

- Track assignments to forwarded `out` parameters separately on the true and
  false paths of short-circuit conditions, including loop exits.

- Supply caller member names, source paths, line numbers and argument expressions
  for omitted optional arguments on source and imported methods. Diagnose invalid
  caller attributes on parameter declarations.

- Bind field and property initializer queries in their declaration context. Report
  incompatible field assignments and expose the expression type before conversion.

- Preserve the declared method parameter and its default value when querying a
  constructor, operator or conversion before collecting diagnostics.

- Fix .NET indexer emission when compiling against framework reference assemblies.
  Reflection can discover and invoke the emitted default member.

- Preserve enclosing generic arguments on references to nested .NET types, including collection builders and nested types that declare additional arguments.

- Preserve generic parameter ownership and nested primitive types when emitting
  references to imported .NET methods and tuple fields.

- Allow extension method calls on nullable values when the selected method accepts
  a nullable receiver. This restores calls to imported .NET extensions on `T?`.

- Preserve core-library identity for nullable value types in imported CLI member
  signatures, including operators on externally declared structs. Normalize and
  retain assembly references used by newly created method and field signatures.

- Preserve resolved generic storage types when reporting constraint violations,
  matching C# semantic-model behavior. Avoid poisoning cross-file property
  signatures before their type arguments' base declarations are complete.

- Add Raven-owned conversion and semantic-result value types with shared C# tests
  for equality, record inheritance/copying, symbol ownership and readonly metadata.

- Accept a single element as a named collector argument, matching normal and
  expanded `params` overload resolution in C#. Infer generic collector elements
  when normal form is inapplicable, including a single scalar or a collection
  supplied as one array element. Preserve duplicate-name rejection for spreads.

- Keep existing warning suppressions active after a `disable-next-line` directive
  expires. A subsequent matching `restore` re-enables the warning.

- Resolve external enum defaults from explicit compilation references when
  writing PE metadata, including references whose file names differ from their
  assembly identities. Applies to normal and retargeted emission.

- Allow interface type patterns and explicit reference casts for open or abstract
  classes whose derived runtime objects may implement the interface. Closed
  classes still require an implementation.

- Preserve parentheses around structural unions nested in intersection type
  displays, avoiding ambiguous neoCLR signatures.

- Preserve imported static factories beside same-named local types, including
  consistent invocation results before and after requesting diagnostics.

- Keep imported `System.Enum` classified as a reference-type base class, fixing
  corrupted enum receiver values in inherited instance calls such as `ToString`
  and `HasFlag`. Concrete enums retain value semantics.

- Normalize union content nullability through the internal nullable-type contract,
  preserving underlying-type and pattern-domain behavior for alternate symbol providers.

- Emit readonly backing fields for get-only and init-only auto-properties, matching
  C# metadata while preserving constructor/init assignment. Writable properties and
  custom `field` accessor bodies retain mutable storage.

- Preserve enclosing logical `&&`/`||` operators after literal, named, comparison
  and range patterns, including unparenthesized control-flow conditions.

- Fix unqualified constructor expressions selecting unrelated global types instead
  of the containing type or a nearer namespace declaration. Preserve local values,
  aliases, import precedence and generic arity selection in shared target binding.

- Emit intermediate member and method receivers before conditional extension
  calls after lowering, preserving null short-circuiting and single evaluation.

- Recognize imported core `Nullable<T>` across reflection contexts, restoring
  nullable-value equality, conditional access and generic substitution for imported
  members. Preserve the open generic definition and reject user-defined namesakes.

- Fix preliminary member signatures missing types in enclosing namespaces,
  which could incorrectly reject valid property overrides depending on declaration
  and semantic-query order. The shared fix applies to .NET and neoCLR binding.

- Route symbol formatting and metadata-identity helpers through internal read-only
  representation contracts in preparation for the Raven compiler port.

- Add `DiagnosticsGenerator --raven-reporters` for Raven diagnostic reporting
  helpers, preserving existing C# output and the separate Raven catalog mode.

- Consider expanded arguments for nullable `params` containers during overload
  selection, matching single-candidate calls for both source and imported methods.

- Apply in-range integer constant conversions to method and constructor arguments,
  including imported methods and expanded `params` arguments, while preserving
  ordinary literal types and rejecting nonconstant narrowing.

- Preserve explicit generic constructor type arguments when overload resolution
  fails, reporting incompatible arguments instead of silently inferring another type.

- Make diagnostic non-reporting scope disposal idempotent, including concurrent
  disposal, so repeated disposal cannot prematurely resume another active scope.

- Give immutable `TypeInfo` results record-class value equality and record display,
  preserving their reference-type representation, constructor and stored properties.

- Preserve implicit zero-argument constructors on structs and record structs with
  other constructors. `self()` zeroes storage without emitting a physical default
  constructor; the explicit constructor still runs its field initializers.

- Resolve unqualified struct override calls through imported virtual-slot chains,
  avoiding false ambiguity between a `ToString` override and inherited members.

- Make `SymbolInfo` a readonly record struct with typed equality and equality
  operators, preserving constructor behavior, display text and field equality.

- Preserve conditional pattern variables when generic argument inference rebinds
  nested calls, without exposing those variables in the else branch.

- Report `Conversion.None` as neither implicit nor explicit. `Conversion` is now
  a readonly value type implementing `IEquatable<Conversion>`, retaining its custom
  symbol-aware equality, hashing and operators.

- Bind escaped `@field` and backtick `field` names as ordinary identifiers,
  including inside accessors, without synthesizing unintended property storage.

- Emit local functions inside interface default bodies as executable helpers,
  rather than abstract interface members imposed on implementing types.

- Allow explicit reference conversions and typed property patterns between unrelated
  interfaces, preserving runtime interface checks and rejecting implicit conversions.

- Separate symbol equality from concrete type implementations through internal
  identity contracts, preserving nullable, structural, generic and Unit identity.

- Keep by-reference and nullable type wrappers out of namespace declarations;
  constructing a type use no longer changes source or imported namespace members.

- Complete source enum constants during cold member lookup, preserving source
  ownership over bootstrap metadata in optional defaults and collection arguments.

- Consider overrides in every partial declaration when checking early abstract
  member obligations, including generated and handwritten syntax-node parts.

- Give immutable `AsyncInvestigationOptions` record value equality in the C# and
  Raven implementations, preserving its reference storage, defaults and factories.

- Give synthesized record-class copy constructors C#-compatible accessibility:
  private for closed records and protected for inheritable records. Mark copies
  with `SetsRequiredMembers` only when the record or a base has required members;
  allow synthesized constructors to emit the marker without a source declaration.

- Preserve nullable value arguments when inferring unconstrained generic `T?`
  parameters. Cold semantic queries now defer incomplete inferred candidates to
  ordinary binding, agreeing with queries made after diagnostics.

- Support readonly record structs and emit C#-compatible readonly/generated-member
  metadata. Import readonly instance methods separately from ref-readonly returns.
  Mark immutable union carriers/cases and their generated storage readonly.
- Diagnose ignored binding prefixes in union case parameter lists (`RAV0342`);
  case payload members remain getter-only.

- Treat unconstrained generic nullable annotations substituted with value types as
  identity conversions, preserving actual nullable-value wrapping. This fixes
  emitted equality for records containing generic union values.

- Honor authored typed record equality through object/interface calls and generated
  operators, including union record payloads. Generate the C#-compatible virtual
  EqualityContract and typed equality hierarchy for reference records.

- Allow record body storage and additional constructors. Generated equality,
  hashing and copies include private instance fields and property backing fields.
- **Breaking:** align generated record display with C# (`Name { Value = text }`):
  print public readable properties/fields, omit private state and string quotes,
  and support `PrintMembers` customization. Empty records no longer synthesize
  a zero-parameter `Deconstruct`. Full C# record compatibility remains in progress.

- Keep exact source member lookup available after incremental edits without
  forcing compilation-wide declaration completion.

- Preserve the distinction between CLR vectors and rank-one multidimensional
  arrays when matching imported method, property and event signatures.

- Terminate reflection identity comparisons of generic definitions across load
  contexts, while preserving definition and constructed-argument distinctions.

- Keep indexed type lookup from recursively binding unrelated member signatures,
  fixing partial generic overrides that depended on file or semantic-query order.
  Qualified expression lookup still completes source members for constructor selection.

- Give `MacroParameterBinding` record-class value semantics, init-only data and
  deconstruction while preserving its reference-type storage and string output.

- Port sixteen symbol, special-type and macro classification enums to the Raven
  compiler implementation, with C# metadata and implementation-ownership parity tests.

- Add opt-in Raven symbol visitor output to BoundNodeGenerator while preserving
  its default C# generation mode.

- Match generic interface implementations by method parameter position and arity
  during CLI emission, including inherited contracts and renamed type parameters.

- Keep imported union constructor xrefs on a visible constructor overload page
  when one exists, avoiding order-dependent links between that page and the union.

- Make `TypedConstant` a readonly record struct with typed equality, equality
  operators, init-only data properties, and deconstruction. Preserve existing
  factory behavior, array storage equality, and `ToString()` output; avoid
  reboxing array payloads when changing the associated type.

- Evaluate enum bitwise constant initializers using their underlying integral
  type, including combined flags and width-correct complements.

- Avoid unused-expression and immutable-collection result warnings when nested
  conditional results feed expression-bodied members or enclosing returned values.

- Emit lambdas in default interface bodies as methods of their closure classes,
  without incorrectly assigning abstract interface method flags.

- Bind collection-builder spreads through their span factory before emission,
  supporting source-defined element types. Preserve explicitly supplied span
  arguments to `params` factories instead of emitting a default value.

- Infer non-nullable whole-value captures for successful property patterns,
  including empty patterns and nullable value-type inputs.

- Resolve inherited interface properties and methods inside default interface
  bodies by unqualified name, preserving generic substitutions and diamond
  inheritance on the shared .NET/neoCLR semantic path. Emit expression-bodied
  interface property/indexer getters with their default implementations rather
  than abstract CLI methods.

- Preserve every namespace/module segment in `MacroSymbol.CanonicalName` for
  source macro declarations. Nested macros now report `Outer.Inner.Identity`
  instead of `Inner.Identity` on both .NET and neoCLR semantic paths.

- **Breaking change:** Rename Raven symbol interfaces without the `I` prefix (`Symbol`, `TypeSymbol`,
  `MethodSymbol`, and related contracts) across both targets and compiler clients.
  Concrete implementation names now disambiguate their roles. This is a source
  and binary API break: update references such as `ISymbol` → `Symbol`,
  `ITypeSymbol` → `TypeSymbol` and `IMethodSymbol` → `MethodSymbol`, then rebuild
  consumers. Symbol semantics and the default .NET target are unchanged.

- Port documentation comments and tags to Raven. Both compiler implementations
  now compare immutable comment contents and ordered tags by value; blank-line
  trimming avoids repeated list shifts without changing normalization results.

- Port symbol display configuration to Raven and give both implementations value
  equality across all display options while preserving clone-based customization.
- Lower field and storage-property initializers before CLI emission, preserving
  object-initializer assignments in static and instance constructors.

- Store iterator pattern bindings in the hoisted fields read across `yield` resumes.

- Infer enclosing generic type parameters from ordinary recursive-call arguments
  without treating unresolved callback hints as inference evidence.

- Keep iterator `out` and `ref` accesses on the hoisted storage used by yields.

- Resolve enclosing static members from nested types and keep local-function
  parameters ahead of later enclosing local declarations.
- Infer lambda return type parameters nested inside generic/array return shapes.
- Traverse tuple elements during capture analysis, preserving captured locals.
- Leave protected regions correctly for loop `break` and `continue`, including
  execution of `finally` blocks.
- Preserve open generic array delegate signatures during persisted .NET emission.
- Emit Raven quoter wrappers with same-line opening braces; retain C# formatting.

- Preserve original source spans and line positions for detached parsed-fragment
  diagnostics, and return directly attached diagnostics for nonrecursive queries.
- Diagnose missing closing braces in type declarations.
- Allow static local functions to call static siblings without exposing captured
  enclosing locals or nonstatic local functions.

- Retain source-tree ownership and parse diagnostics on compilation units returned
  by `SyntaxFactory.ParseCompilationUnit`, including source-backed diagnostic locations.
- Include zero-width diagnostic markers at queried span boundaries, so missing
  delimiters at EOF remain visible through node and token diagnostic queries.

- Count syntax-tree printer depth from zero so finite `MaxDepth` values retain
  the requested number of descendant levels, including trivia and structured trivia.

- Preserve recovery diagnostics on internal node-only parsing results and honor
  the statement parser entry point's `consumeFullText` option.

- Allow the declaring call to initialize `out let` and `out val` locals,
  while still rejecting later assignment or writable by-reference use.
- Infer newly declared output locals from the selected overload, including
  overloaded metadata APIs and generic calls; do not read them during preliminary
  input-type inference or use their unknown output types to break overload ties.

- Dispatch requested name syntax through the name parser before general
  expressions, preserving qualified-name nodes instead of member-access nodes.

- Diagnose missing closing delimiters in tuple, collection and array expressions
  while retaining missing tokens and the original source.
- Retain definite `out` assignments performed in a `while` condition for both
  the body and normal exit, preserving short-circuit checks.

- Give local functions declaration-scoped symbol identity so same-signature
  helpers in different methods retain their own bodies and capture frames.

- Keep a parenthesized condition separate from a following line-broken statement
  body instead of speculatively consuming the body as a cast operand. Same-line
  casts in conditions remain supported.

- Parse explicit-interface indexers written as `Interface.self[...]` and record
  their property/accessor implementation links, including expression-bodied getters.
- Preserve unexpected tokens in type-member accessor lists during recovery instead
  of silently dropping source text.

- Exclude local function declarations from enclosing unreachable-statement results
  and warnings, while analyzing their own bodies independently.

- Diagnose missing delimiters in positional, sequence, dictionary, member and
  nominal deconstruction patterns while preserving the source and missing tokens.

- Keep pattern combinators outside comparison/range operands and constant
  expressions, including `> 1 and < 10`; parenthesized operands retain ordinary
  expression operators.
- Recognize forwarded `out` assignments performed in an `if` condition before
  either branch, including unary negation, while retaining short-circuit checks.

- Preserve unexpected tokens in extension members and accessor lists as skipped
  syntax during recovery, retaining source text and diagnostics.

- Preserve and diagnose unexpected tokens in global import blocks, including
  unterminated blocks, instead of silently discarding their source text.

- Emit captureless lambdas in generic methods with correctly owned closure type
  parameters, keeping enclosing-type and method parameters distinct.
- Evaluate enum initializers through shared constant evaluation, including metadata
  constants. Allow a member at the underlying maximum; diagnose overflow only
  when a subsequent member needs an out-of-range implicit value.

- Preserve misplaced import and alias directives at their original source positions
  as skipped syntax instead of reordering the syntax tree during recovery.
- Give self-only local functions their lexical method closure before defining
  hidden parameters, preventing incompatible frames when sibling functions call them.

- Support relational comparisons between values of the same enum type, preserving
  signed and unsigned underlying representations. Portable lowering supports the
  same comparisons for its currently admitted `int`-backed enums.

- Resolve inherited instance properties and fields in property patterns using shared
  member lookup, including nested paths and members imported from .NET assemblies.

- Recover from unexpected enum-member tokens without repeating the same input;
  preserve skipped source and report a diagnostic. Missing syntax tokens now retain
  their missing state when copied with trivia, diagnostics, annotations or raw kind.

- Recognize `extern` in macro-declaration modifier lookahead and preserve extern
  macro declarations at compilation-unit and namespace scope.

- Store an attached-macro `#` on its attribute list, preserving `#[A]` source
  order, token positions, formatting, completion and macro-preview selection.

- Report the missing closing bracket in unterminated attribute lists.

- Keep return-type attribute lists after the arrow token in syntax trees, preserving
  source text and child positions for clauses such as `-> [A] string`.

- Do not require returning or throwing match arms to convert a nonexistent value
  to the enclosing function return type.

- Preserve explicit return expressions when reparsing a final conditional inside
  a statement-form match arm as a block value.

- Preserve the original instance receiver in iterator bodies, including field
  reads/writes and instance member calls across yields.

- Preserve diagnostics and previously attached annotations when adding annotations
  to syntax nodes; adding an empty annotation collection preserves node identity.

- Report the missing `)` in incomplete `new(` generic constraints instead of
  incorrectly requesting an operator.

- Emit property patterns over nullable collections of source-defined types using
  the existing input local when no separate object temporary is needed. Patterns
  such as `items is { Count: > 0 }` no longer fail during emission.

- Preserve the value of a final `if`/`if let` with an `else` inside a block
  expression. Nested conditionals now supply the block result without extra
  parentheses; explicitly terminated and non-final conditionals remain statements.

- Preserve an absent last token when delegating through a parser context. Token
  boundary checks before the first consumed token no longer throw merely because
  the parent context has no last token yet.

- Emit captured local accesses in generic methods against the constructed closure
  type. Generic methods that share locals with callbacks no longer fail at runtime
  with `BadImageFormatException`.

- Export collection-parameter metadata for non-array `params` collectors when
  supported by the selected framework, allowing expanded C# calls to Raven
  methods, constructors and delegates. Recognize collection-parameter metadata
  when importing .NET libraries, including cold overload candidate checks.

- Count guaranteed `out` assignments in local-variable initializers when checking
  normal method exits. Conditional short-circuit calls still do not establish
  definite assignment.

- Honor parenthesized pattern grouping, including `not (A or B)`, rather than
  interpreting an unnamed single grouped pattern as positional deconstruction.
  Preserve grouping in `ParenthesizedPatternSyntax`; `(pattern,)` remains an
  explicit one-element positional pattern and retains its required separator.

- Accept writable `ref` arguments for read-only `in` parameters during overload
  resolution, including numeric .NET `Volatile.Read` overloads.

- Preserve unconstrained generic parameter representation through nullable
  annotations during emission. Generic record equality now compares both value
  and reference payloads without generating invalid boxed arguments.
- Emit conditional access returning source-defined enum values through mapped
  nullable constructors, including null-coalescing fallbacks.

- Emit conversions to imported `System.Nullable<T>` operator parameters using the
  same nullable representation as conversion classification. Value-type equality
  operators with nullable parameters no longer fail during emission.
- Syntax reflection helpers recognize tokens in concretely typed syntax lists and
  separated lists, including separators; token-list lookup requires membership.

- Emit null coalescing over nullable source-defined structs, including generic
  structs, using constructed nullable accessors. This avoids an unsupported
  reflection lookup while preserving single evaluation and fallback short-circuiting.
- Preserve ordinary static-class private access in methods explicitly marked with
  `ExtensionAttribute`. Such methods can call their own private helpers without
  gaining access to private members of the receiver.

- Keep abstract properties free of synthesized backing storage. Their metadata
  contains abstract accessors without a backing field, and initialization analysis
  no longer warns that the abstract contract needs a value.

- Exclude inaccessible base methods and fields from hiding diagnostics. Derived
  types can reuse private base implementation names without spurious `RAV0331`
  warnings; accessible base members still require explicit hiding intent.

- Respect contravariant, covariant and invariant generic inference bounds in
  either parameter order. A comparer that accepts nullable strings no longer
  makes an otherwise non-null string type argument nullable. This also preserves
  the element types in dictionary-copy and string-normalization pipelines.
  Cold symbol queries inside their callbacks bind the enclosing executable body
  and agree with queries made after diagnostics.

- Preserve nullable generic arguments on imported CLI interface declarations,
  including inherited and constructed interfaces. StringComparer now retains its
  nullable comparer contract. Metadata projection uses the loaded image snapshot;
  Interfaces exposes declared edges and AllInterfaces includes inherited edges.

- Resolve enum constants through a simple name that also denotes a value of the
  same enum type, including property assignments and optional parameter defaults.
  Such access does not evaluate the same-named property getter.

- Include arrays' base and interface contracts in common-type inference.
  Coalescing an `IEnumerable<T>?` with a `T[]` fallback now preserves the
  generic enumerable contract, in either operand order.

- Reconcile nullable `JsonSerializer.Deserialize<T>` results explicitly in
  Raven.Core's Optional and Result converters while preserving default/null
  payloads and existing case selection.

- Prefer delegate hints with a compatible explicit lambda parameter count
  during invocation argument binding. Conditional-access calls such as
  `values?.Select(value => value)` no longer retain diagnostics from indexed
  overloads that are not selected.

- Retain nullable and non-nominal operands during common-type inference. Mixed
  `string`/`object?` lambda returns infer `object?`; array operands no longer
  disappear from the common-type search.

- Infer an empty collection branch's target from the other `if` branch when no
  surrounding target is available, in either branch order. Preserve pattern
  scope, explicit targets and runtime branch evaluation.

- Preserve nullable generic uses inherited from CLI declaration contexts. LINQ
  `FirstOrDefault<string>()` now retains its nullable result, while `First<string>()`
  and value-type invocation results retain their existing non-nullable behavior.
  Interface signature matching ignores annotation-only value substitutions while
  retaining genuine nullable-value parameter distinctions.

- Preserve generic contracts in common-interface inference, including interface
  operands themselves. Prefer a unique most-specific shared interface and retain
  the class/object fallback for incomparable contracts. Reference `if` branches
  now use the same nominal inference rule.

- Expose implicit parameterless constructors for imported value types without a
  declared one and zero-initialize their values. Preserve explicit constructor
  bodies, initializers and generic constructor identity across semantic queries.

- Preserve imported CLI init accessor kinds, rejecting ordinary writes to C# init
  properties while retaining object-initializer and derived-constructor access.

- Honor init-property assignment on `self`/`base` during constructors, initializer
  blocks and init accessors, including inherited and metadata properties. Invoke
  init setters for assignment and updates while retaining construction-only writes.

- Separate syntax-tree creation, navigation and diagnostics from parsing in the
  C# bootstrap to support the direct Raven runtime port, preserving existing APIs.

- Preserve external diagnostic locations' supplied source spans and include file
  and line information in their equality and hashing.

- Suppress implicit default constructors when another partial declaration supplies
  an instance or primary constructor, preserving the combined type's constructor
  contract and avoiding spurious zero-argument base-call diagnostics.

- Preserve inheritance modifiers on preliminary property accessors and admit
  later partial base signatures before override lookup, avoiding query-order
  dependent rejection of valid property overrides.

- Dispatch green missing-expression nodes to visitor defaults without recursively
  re-entering `Visit`, for generic and non-generic visitors.

- Resolve enclosing namespace types and relative namespace names from dotted
  namespace declarations, preserving lexical type/import precedence before global
  fallback. This also restores ordinary access to enclosing framework namespaces.

- Recognize explicit reference casts from nullable sources using their underlying
  nominal relationship, preserving C# null/identity/invalid-cast behavior. Keep
  nullable-reference narrowing explicit, including conversion to `object`.

- Preserve nullable tokens and trivia in the base syntax rewriter. Present nullable
  tokens now dispatch to the ordinary token override; absent tokens remain absent.

- Keep namespace-qualified constructor lookup source-owned during declaration
  binding, avoiding bootstrap metadata accessibility errors that depended on
  whether diagnostics or symbol queries ran first.

- Preserve array-valued attribute constants of arbitrary length without throwing
  during semantic queries or emission, including expanded `params` arguments.

- Bind .NET nullable value wrapper APIs such as `GetValueOrDefault`, `HasValue`
  and `Value` through an explicit target contract. Resolve the generic nullable
  special type correctly and preserve its receiver representation during calls.

- Recognize known reference types through source and metadata class constraints,
  including chained parameters, while keeping interface/value/enum constraints
  distinct. Class-constrained suppressed-null returns now bind correctly.

- Infer tuple element names from identifier and member-access expressions, with
  duplicate/reserved-name fallback and explicit target names preserved, for both
  .NET and neoCLR tuple representations.

- Recognize implicit reference conversions from generic parameters through class
  constraints and chained type-parameter constraints to their effective base types.

- Expose annotation-only generic struct return values as unlifted invocation
  results, fixing `FirstOrDefault(predicate)` while preserving genuine nullable
  value results and method-signature annotations.

- Prefer a derived class's same-signature method over its inherited declaration
  during overload selection, retaining inherited overloads with other parameters.

- Clarify required typed-list elements and nullable green-rewriter copy buffers
  in both compiler sources, preserving existing list access and rewrite behavior.

- Compute green-list spans across empty boundary slots without throwing; lists
  containing only empty slots have empty spans in both compiler sources.

- Make required structured-trivia child-slot assumptions explicit in the C# and
  Raven sources, preserving existing directive and skipped-token behavior.

- Align green syntax-list child annotations with existing nullable-slot behavior
  in both compiler sources, preserving required arrays and empty-slot traversal.

- Compare synchronous lambda result conversions when selecting callable
  overloads, fixing numeric LINQ selector choices. Infer callback inputs from
  ordinary arguments per overload, including static extension-method calls.

- Align default-token and green trivia-list nullability annotations with runtime
  behavior in both compiler sources; retain checked non-null trivia slots and
  compute trivia-list width once during construction.

- Keep imported and qualified types source-owned in preliminary method
  signatures when a bootstrap assembly defines the same metadata names, avoiding
  false override diagnostics during declaration completion.

- Preserve collector behavior for nullable `params` arrays and collection
  interfaces, including empty/expanded calls and normal-form null arguments.
  Nullable array collectors now retain .NET parameter-array metadata.

- Preserve source ownership of qualified non-generic aliases during ordinary
  declaration setup as well as suppressed namespace lookup, preventing bootstrap
  metadata types from leaking into Raven override signatures.

- Align green-node slot and token-trivia nullable annotations with their existing
  null-as-empty behavior in both compiler sources. Preserve the green-list
  constructor's null-item-array rejection.

- Allow `null!` with an available reference target in returns, typed initializers,
  assignments and arguments, preserving null at runtime. Cold semantic queries
  resolve the contextual suppression type instead of reporting an untyped null.

- Allow ordinary value copies from scoped references into `ref`/`out` storage,
  including assigned `out` parameters. Continue rejecting scoped ref-like values
  that would escape through those assignments.

- Require `!` to be attached to every freestanding macro name. Whitespace or
  comments before the bang preserve ordinary syntax, including `if !foo()`;
  `if! foo()` remains an expression-header macro candidate.

- Compare and hash nullable types structurally through their underlying types,
  preserving alias identity in nullable arrays and generic signatures. Overrides
  using aliased nullable array parameters now match their base declarations.

- Keep member, invocation and index chains within conditional access, preserving
  single receiver evaluation and skipping branch arguments when null. Parentheses
  terminate the chain. Nullable and carrier binding share chain traversal, and
  operations expose the implicit nullable conditional receiver explicitly. Correct
  Optional input/output payload metadata and preserve carrier payload locals
  across nested emission so mapped chains can change their payload type.

- Correct trailing-trivia spans to include leading-trivia width and let
  `SyntaxNode.FindTrivia` find trailing trivia instead of treating it as token text.

- Resolve qualified type aliases to matching source declarations during early
  declaration binding, even when the bootstrap assembly contains the same type.
  Preserve source assembly ownership independently of source-file order.

- Validate all node/separator slots in `IsSoundSeparatedList`, accepting valid
  multi-node lists and trailing separators. `GetSeparator` now retrieves trailing
  separators while retaining bounds checks for empty lists and invalid indices.

- Port encoded-string literal payloads to Raven and give both compiler codebases
  record value semantics: text, encoding and interpolation state determine equality
  and hashing, including equality of tokens holding independently created payloads.

- Add explicit `--raven-syntax-tree <directory>` generator output, assembling Raven
  nodes, factories, hierarchies, kinds/facts, visitors and rewriters in both tool
  codebases. C# output remains the default. Escape dollar signs in generated Raven
  token literals so token factories and facts preserve text instead of interpolating it.

- Generate Raven red syntax factories in both node-generator implementations,
  preserving automatic defaults and XML-defined overloads, aliases and summaries.
  Shared C# tests execute generated factories on .NET; production output remains C#.

- Discover source extension methods, properties and indexers on cold semantic
  queries after adding import trees, including anonymous and attributed extension
  declarations. Lookup completes candidate files without requiring full diagnostics
  or declaring unrelated ordinary types.

- Add Raven red-node declaration output to both node-generator implementations,
  retaining typed constructors, cached children/lists, positions, updates and
  visitor dispatch. Production generation continues to emit C#.

- Resolve qualified source types during lazy declaration binding instead of
  treating their temporary absence from metadata lookup as a missing type. This
  preserves constructor delegation in generated, multi-file syntax hierarchies.
  Bind explicit initializers after declaration binders are ready and retain their
  declaration diagnostics across rebinding.

- Emit generic null patterns correctly for reference, value and nullable-value
  type arguments, including nullable reference bounds. Generic `is null` and
  `is not null` no longer attempt to use Nullable<T> members on a type parameter.

- Preserve nominal base and interface relationships through nullable reference
  generic bounds. Explicit casts to `T` constrained by `Base?` and interface
  membership queries on `T : IMarker?` now retain their underlying relationships.

- Declare matching source-base signatures before override validation, including
  methods in later partial declarations. Valid derived overrides no longer depend
  on whether another semantic query has already discovered the base method.

- Preserve unchanged green syntax lists and dispatch their tokens/trivia through
  concrete rewrite hooks. Changed lists retain annotations and diagnostics, remove
  deleted nodes, and preserve item order.

- Generate Raven syntax rewriter partial methods in both compiler tool codebases,
  including optional children, typed visits and syntax-runtime list hooks. Shared
  C# tests execute identity-preserving and replacing rewrites on generated nodes.

- Emit generic and non-generic Raven syntax visitor partial classes from both
  generator implementations, preserving transitive node dispatch and default
  visitor callbacks. C# output remains available.

- Report delegate signature accessibility errors even when declaration completion
  reuses previously discovered runtime members, preserving their symbol identity.

- Refresh virtual/override flags when rebinding a reused expression-bodied
  property getter. Generated hierarchies no longer intermittently fail to load
  because an abstract property override was emitted as a nonvirtual method.

- Begin Raven green-node and factory source output in both generator implementations,
  with shared C# tests compiling and executing a generated hierarchy. Preserve C#
  output and explicitly annotate nullable green slots in both output paths.
- Fix generic override matching and direct-call candidate suppression, support
  covariant reference-return dispatch on capable CLI targets, preserve nullable
  reference membership in nominal constraints, and target-type constructor
  initializer arguments. These gaps were exposed by generated Raven syntax nodes.

- Preserve nullable target types when binding conditional branches. Expressions
  such as `let value: int? = if flag { 7 } else { null }` now retain the selected
  value; nullable property initializers no longer emit invalid CLI programs.

- Initialize captured `for` variables before each loop-body execution in CLI
  output, keeping direct reads and immediate callbacks in agreement for array,
  span, range and enumerator loops.

- Preserve ordinary negated conditions such as `if !flag` during macro
  lookahead. Keyword macro aliases require an adjacent bang (`if!(...)`);
  whitespace or comments before the bang retain the keyword's language meaning.

- Infer abstract common base classes for conditional branches, supply collection
  elements as one argument to non-params `ReadOnlySpan<T>` builder factories, and
  infer callback inputs from ordinary arguments after overload shape filtering.
  These fixes were exposed by the Raven green-node-generator translation.

- Preserve captured local storage across synchronous iterator resumptions in CLI
  output. Keep nested callable bodies independent of iterator lowering, avoiding
  missing-local emission failures when iterator callbacks capture loop variables.

- Account for the hidden closure argument when emitting captured local-function
  parameter metadata. Authored values, defaults, `ref` and `out` parameters now
  use their correct argument positions in CLI output.

- Emit public XML signatures against selected framework reference assemblies,
  avoiding leaked `System.Private.Xml`/`System.Private.Xml.Linq` dependencies in
  C# consumers of Raven libraries.

- Preserve separate collection element types in serialized syntax-generator
  models, so element-type changes affect generator input hashes. Normalize
  inline `SeparatedList<T>` types as well as `List<T>`.

- Capture the enclosing instance for local-function `self`, unqualified fields,
  properties and method calls. Preserve static boundaries instead of emitting
  instance access without a receiver.

- Bind and validate the emitting compilation even when workspace or analyzer
  diagnostics are supplied from another compilation. Preserve those diagnostics
  without duplicating compiler diagnostics, and reject source errors before
  entering either target backend.

- Emit the declaring-type required-member marker alongside required properties
  and fields, avoiding malformed required-member metadata in C# consumers.
  Imported constructors recognize only the actual `SetsRequiredMembers`
  attribute, rather than treating unrelated attributes as that contract.

- Support implicit `Index` access through integer indexers with `Length` or
  `Count`, including `List<T>[^1]`, assignment and compound mutation. Preserve
  explicit overload priority, single evaluation, value receiver storage and
  semantic-model indexer identity. Portable lowering now supports captured
  managed-reference locals under its existing target capability.

- Resolve nested types in containing-type declarations and member signatures.
  Preserve trailing range-expression values in expression blocks, honor unsigned
  constant operand conversions, and retain definite `out` assignment from the
  always-evaluated left operand of short-circuit expressions. Accept literal
  patterns at newline, semicolon and end-of-file boundaries.

- Add `T[](count)` array allocation with default-initialized elements, a single
  evaluation of the count, known-length type inference, and semantic
  array-creation operations. .NET remains
  the default target; shared portable lowering also represents the allocation.

- Restore conditional-compilation state when rewinding lexer checkpoints, so
  rereading an active branch after scanning `#else` does not disable its text.

- Accept nullable reference operands in `as` casts. The shared binder now tests
  reference compatibility independently of nullability; native portable emission
  returns null for null or mismatched references and evaluates the operand once.

- Support `init(...) : self(...)` constructor delegation, with ordinary overload
  resolution, cycle diagnostics and single execution of instance initializers.
  Preserve the annotation constructor overloads in the Raven port. Semantic
  symbol queries resolve both `self` and `base` initializer targets.
- Port syntax annotations and lexer interfaces to Raven with shared C# contract
  tests, preserving constructor signatures, equality and metadata shape.

- Port conditional-directive expression evaluation, directive metadata and kind
  to Raven, retaining the same C# tests against both implementations.
- Preserve a record class's runtime type when copying through a base-typed `with`
  expression. Emit the clone contract needed by C# consumers, and include the
  same synthesized copy operation in neoCLR native declaration planning.

- Complete field initializers on their canonical symbols when full binding
  revisits declarations, preserving calls to later-declared factory methods
  instead of emitting stale recovery defaults.

- Emit the .NET extension-container attribute for explicitly attributed extension
  methods, including partial types, so C# consumers discover them. Avoid duplicate
  attributes when the container is explicitly marked.

- Support `out _` arguments with separate temporary storage after overload
  selection. Output discards do not contribute generic inference or prefer an
  output type; `ref _` and `in _` remain invalid.

- Port identifier and operator syntax facts to Raven. Extend the retained node
  generator with Raven keyword, token-text, precedence and node-classification
  output from the shared models, preserving the C# output mode.

- Port string-literal decoding helpers to Raven and fix `\0` decoding in both
  implementations. Add shared escape, Unicode scalar and consumed-width tests.
- Support range slicing of .NET `Span<T>` and `ReadOnlySpan<T>` through the target
  runtime contract, preserving storage aliasing and single receiver/range evaluation.
  Retain stack, local-reference and scoped origins through ref-like calls and
  result blocks so slicing cannot bypass lifetime diagnostics.
- Keep an earlier nested local visible when an enclosing block declares the same
  name later; retain use-before-declaration errors within the local's own scope.

- Generate the Raven compiler diagnostic catalog from the same XML model as C#,
  retaining lazy descriptor creation, IDs, messages and lookup contracts. Add
  shared C# catalog tests and cross-assembly checks for every descriptor field.
  Normalize an unnecessary C# escape in the shared XML and quote model text
  explicitly in each output language, preserving existing C# diagnostic text.

- Bind null-coalescing assignment (`??=`) with lazy right-hand-side evaluation,
  skipped setters for existing values, and single evaluation of receiver/index
  locations. Preserve assignment's `unit` result, including nested statement-only
  blocks consumed as expressions.

- Port resource-backed localizable strings and implement current-UI-culture
  resource lookup in both compiler codebases. Give literal and resource-backed
  strings explicit, culture-stable equality and hashing; retain reference identity
  by default for custom localizable-string implementations.

- Emit parameter-array metadata for array collectors so C# consumers can use
  omitted or expanded arguments on Raven methods, constructors and delegates.
  Preserve collector flags on delegate signatures and avoid duplicate runtime
  members during repeated declaration completion.
- Port diagnostic primitives alongside C# and share their C# contract tests.
  Make descriptor ID equality explicit with typed equality and matching operators
  in both implementations, retaining the existing ID-only hash/equality policy.

- Preserve source type identity during import binding when referenced assemblies
  expose the same namespace and metadata name. Declaration-time lookup uses source
  declarations instead of replacing them with provisional metadata symbols.

- Generate the Raven compiler port's `SyntaxKind` enum from the shared syntax
  model using the retained C# node generator, with cross-assembly name/value checks.
  Port the lexer token value type and reuse C# tests for its constructor and value
  contracts. The production C# syntax-kind output and token API are unchanged.

- Port the lexer input boundary, `SeekableTextSource`, to Raven and fix bounded
  buffering in both implementations: preserve unread lookahead and live checkpoints
  while trimming consumed history. Validate constructor inputs and reuse C# tests.
- Apply Raven's public-by-default member convention throughout the compiler port;
  keep private implementation details explicit and preserve API accessibility.

- Port `AnsiColor` and `AnsiExtensions` alongside their C# implementations. Expand
  shared text tests for ANSI sequences, stream encoding/disposal, checksums and
  line enumeration; retain C# tests against both implementations.

- Diagnose malformed extension storage declarations without crashing when a
  synthesized property has no accessors. Retain its declared type during recovery;
  valid accessor-based types and generic substitutions keep their existing behavior.

- Enable the side-by-side Raven `SourceText`, `TextLine` and `TextLineCollection`
  implementations. Reuse the existing C# snapshot tests against both assemblies,
  covering edits, change ranges, readers, line collections, writes and cancellation.

- Resolve normalized core-library type scopes from all available selected
  framework declarations, including `MemoryExtensions` and `LazyInitializer`.
  This fixes `TypeLoadException` in Raven snapshot edits, writes and lazy lines
  when executing against .NET reference-assembly builds.

- Emit `DefaultMemberAttribute` for ordinary instance indexers so C# consumers
  can use `[]` on Raven classes and structs. Preserve explicitly authored metadata
  and exclude extension and explicit-interface-only indexers from synthesis.

- Support string range slices on .NET, including stored ranges, inclusive and
  from-end bounds, with single receiver/bound evaluation and UTF-16 offsets.
  Runtime member selection is owned by the target contract; native string
  slicing remains an implementation gap.

- Preserve enclosing generic arguments in nested member signatures when a generic
  method returns a nested type. `ImmutableArray.CreateBuilder<int>()` now exposes
  `Add(int)` and an `ImmutableArray<int>` result through the compiler symbol API
  and emits runnable calls.

- Give `FileLinePositionSpan`, `TextChange` and `TextChangeRange` record value
  semantics in both compiler codebases, with shared equality, hashing,
  deconstruction and copy coverage. Replace mutable `NoChanges` caches with
  immutable empty collections. Define matching line-span display strings in both
  implementations; retain custom change display strings and coordinate validation.

- Prefer an applicable overload requiring no omitted arguments when supplied
  parameter types are equivalent and conversions otherwise tie. Preserve genuine
  ambiguity when both candidates need defaults. This fixes ordinary
  `StreamReader(stream, encoding)` construction encountered in the Raven port.

- Make `LinePositionSpan` a positional record struct in both maintained compiler
  codebases, with value equality, deconstruction and init-only coordinate
  properties. C# uses `readonly record struct` to preserve value-object intent.
  Constructor parameter names now match the `Start` and `End` properties.

- Emit collection API scopes using their selected reference-assembly declarations,
  so C# consumers of Raven libraries can use `List<T>` and enumeration interfaces
  without referencing `System.Private.CoreLib`. Retain runtime behavior coverage.
- Preserve constructed generic interface identity and static explicit members in
  CLI metadata import. Ordinary numeric constant access such as `int.MaxValue`
  now excludes private explicit interface properties instead of reporting an
  accessibility error; add symbol and lookup regressions discovered by the port.
- Start the .NET-hosted Raven compiler source port with text coordinates and
  line lookup, retaining the C# implementation and linking shared C# tests into
  separate parity projects. Keep public type names and direct translations;
  record implementation identity independently of runtime target coverage.
- Reject `TextSpan` construction when `start + length` cannot fit in `int`,
  preventing negative wrapped end positions. Apply the fix to both the C# and
  Raven implementations with shared boundary regression tests.

- 2026-10-31: Enable public concrete static interface helpers and properties on
  nongeneric interfaces for the native neoCLR target. Preserve direct-call bodies
  and distinguish them from abstract implementation obligations across metadata
  imports. Keep admission behind an explicit target capability; .NET defaults and
  default-instance-body support are unchanged. Add factory/import regression probes.

- Revise the bootstrap plan to port the compiler alongside the maintained C#
  implementation, reuse or port existing tests, and fix shared bugs and gaps in
  both codebases. Defer the C# freeze until parity and self-hosting; evolve toward
  idiomatic Raven and later neoCLR hosting. C# API migration is no longer a
  required intermediate stage, and .NET remains the default output target.

- Move binding feature capabilities and special-type normalization behind target
  contracts. Keep .NET defaults, ordinary constraint conjunctions and user-defined
  `ReturnType<T>` names; preserve native function projections, Character policy,
  selected primitive owners and existing unit/pointer bridge mappings.

- Move array range-access runtime-helper selection and neoCLR slice-result
  validation from binding into target contracts. Preserve .NET array-copy
  defaults and neoCLR view binding, with shared range conversions and diagnostics.

- Separate target composition from .NET metadata-session, reflection and host
  services in preparation for bootstrapping. Preserve .NET defaults, explicit
  native import, backend selection and incremental reuse behavior; record the
  remaining shared-semantic and target-policy boundaries.

- **2026-10-31:** Lower neoCLR interface calls on constrained declaring-type parameters
  through borrowed constrained dispatch, including receivers held in locals.
  This preserves value receiver mutations and supports typed middleware adapters
  without boxing or untyped service resolution. Requires the matching neoCLR
  metadata writer's owner/nominal bound validation; ordinary .NET emission is unchanged.

- **2026-10-31:** Expose the optional structural `Function` inspection property on
  neoCLR function types and `func`-constrained type parameters, including imported
  parameters, binder lookup, semantic symbols and completion. Lower access through
  the explicitly configured runtime introspection context, preserving receiver
  evaluation and generic Object conversion. Ordinary .NET delegates and
  unconstrained parameters retain their existing member contracts. Permit ordinary
  instance calls on captured primitive value snapshots in portable lowering by
  making a temporary receiver copy, matching existing captured value semantics.
  Infer named-method function values for `func` parameters and preserve native
  instance-method function constraints through explicit writer contracts. Permit
  native references to nongeneric module-level functions from a referenced library,
  enabling one handler library to serve both an application and its tests.

- Keep cold semantic queries independent of query order when a top-level function
  uses a type imported from another source file. Resolve deferred imports from
  source declarations before completing function signatures, preventing cached
  error parameter types in editor queries.

- Preserve readonly struct fields during .NET instance calls by using defensive
  receiver copies outside the declaring constructor. Mutable fields retain their
  addressable storage, and constructors may initialize their own readonly fields.

- Make namespace-qualified type binding use the same canonical metadata selection
  as imports and metadata-name queries when references contain duplicate type names.
  Preserve generic arity and local source declaration precedence.

- Clarify target ownership in tests and documentation: shared language features
  remain unmarked, exclusive facilities are labeled .NET only or neoCLR only,
  and runtime representation is described separately. Structural unions are shared;
  intersection types are native-only, while .NET retains conjunctive constraint syntax.
  Document neoCLR `module` declarations alongside .NET `namespace` declarations.
  Group native Self contracts, intersection types and structural function category
  constraints under neoCLR-only features in the language reference and website.

- Preserve target-specific documentation identities for namespace functions and
  constants: neoCLR uses their native namespace owner, including global members,
  while .NET retains the generated `NamespaceMembers` carrier. Imported native
  members use the same identities as source XML and Markdown sidecars.

- Reconcile the .NET and neoCLR compiler lines while preserving explicit target
  selection. Native development history is retained in the
  [neoCLR changelog archive](docs/compiler/history/neoclr-changelog-through-2026-10-30.md);
  current integration evidence is tracked in the
  [reconciliation ledger](docs/compiler/architecture/target-reconciliation-2026-10.md).

- **2026-10-30:** Bind null optional-parameter metadata constants on value types as zero initialization, including CancellationToken. Preserve reference-null defaults and avoid invoking value-type constructors for omitted arguments.

- Extend unsafe extraction warning `RAV9037` to carrier postfix `!` on Result and Optional; nullable suppression and plain-value `!` are excluded.

- Add postfix carrier `!` (unwrap or fail), including chaining and custom propagation contracts; .NET throws `InvalidOperationException` on failure. Existing nullable suppression remains unchanged. Document the operand-dependent syntax in the website tour, C# guide, and searchable language reference.

- **2026-10-28:** Support attributes on type and method generic parameters, including parsing before variance/constraints, semantic-symbol attributes, ordinary `AttributeUsage` validation, and CLR `GenericParam` custom-attribute emission/import. `GetDeclaredSymbol` now resolves generic parameter declarations.

- Update Raven code highlighting for whole backtick and `@`-escaped identifiers, including function/type declarations, attribute arguments, and references; verify grammar-only rendering and use the highlight.js function scopes for consistent theme colors.

- **2026-10-26:** Infer named function and method parameter types from nominal
  deconstruction patterns, allowing `SubmitOrder(let orderId)` without repeating
  `: SubmitOrder`. Resolve namespace-qualified pattern heads without spurious
  union-qualifier diagnostics. Document nominal and positional parameter deconstruction,
  including the single-component form `(let orderId): SubmitOrder`.

## 0.1.16 - 2026-10-26

### Breaking changes

- **Macro implementation metadata:** compact `macro Name` declarations now emit `NameMacro` instead of a position-derived provider class name. Macro symbols retain `Name`; attached lookup accepts `Name` or `NameMacro`, including qualified names, using exported names so existing compiled providers remain discoverable. Aliases and freestanding lookup are unchanged. Rebuild consumers that directly reference generated provider types. Raven.Macros Error/ErrorMessage cooperation recognizes both spellings when rebuilt.

- **Optional naming:** `System.Option<T>` is now `System.Optional<T>`. Update type references, `System.Option.*` imports, and references to the renamed converter and extension container types. No `Option` compatibility alias is provided; rebuild libraries and consumers against matching runtime libraries. `Some`/`None` cases and the Optional JSON representation are unchanged. See [Optional migration details](docs/compiler/optional-naming.md).
- **Result failure case:** `Result<T, E>.Error` is now `Failure`. Update construction, patterns, generated case-type/reflection references, and serialized case tags, then rebuild consumers. Tagged Result JSON now uses `"case": "Failure"`; migrate stored `"Error"` tags and external producers/consumers. No library `Error` or `Err` alias is provided. Compiler recognition of legacy Error-shaped results does not preserve the renamed library API or JSON contract. `Ok`, `MapError`, and `UnwrapError` retain their names. See [Result migration details](docs/compiler/result-case-names.md).

### Changes

- **2026-10-26:** Restore `MacroExpansionDiagnostic.Error` calls in the observable and reactive macro samples; the Result case rename does not rename diagnostic APIs.

- **2026-10-26:** Preserve operator and conversion signature syntax in symbol display when identifier escaping is enabled.

- **2026-10-26:** Reduce compiler allocations when applying source edits, trimming multiline string indentation, and scanning identifiers and keywords. Preserve source snapshots, token text, values, and line endings.

### 2026-10-26

- Align interface member accessibility with C#: preserve public defaults and
  explicit access levels, reject private abstract requirements, expose default
  instance virtualness consistently, emit private helpers as nonvirtual, and
  require public members for implicit implementation.

- Support backtick-delimited identifiers in declarations, references, member access,
  and macro-generated syntax. Preserve exact contents as symbol and metadata names
  in the ordinary identifier namespace, without Unicode normalization; reject empty
  and multiline names. Update completion insertion, symbol display, interface member
  generation, syntax factories, and TextMate highlighting.

### 2026-10-23

- Preserve source mappings when lowering arrow-bodied members, including constant-result macro expansions, so debugger sequence points retain the authored fragment or invocation.

- Correct synthesized `Program.MetadataName` in named namespaces so `GetTypeByMetadataName("Samples.Program")` resolves the entry-point container using the ordinary named-type API contract. Cover symbol lookup and emitted entry-point identity.

- Restore the standard `#[Error]` macro name accidentally changed during the Result case migration. Preserve explicit `MSBuildSDKsPath` when initializing project evaluation, and make repository sample validation select repository SDK props as well as targets, avoiding stale `System.Option.*` imports from an installed SDK. Refresh the TestApp syntax construction and stale constant-default/lowering-trace fixtures, retaining Error-shaped custom-union conversion coverage.

- Rename System.Option<T> to Optional<T>, retaining Some/None and the propagation/JSON semantics. Add internal OptionalFacts, and migrate compiler and SDK prelude imports, compiler conveniences, framework projections, analyzers, editor support, converters, samples and docs on both targets. This is a source/metadata breaking rename: rebuild consumers. Preserve independent Error names in domain-union regression fixtures. Use the owning semantic model for conditional-call symbols on detached macro syntax, fixing editor queries. 157 final regression checks and 84 main Raven.Core tests pass; both branches also pass 18 conditional-attribute tests, and main passes 144 editor tests (three existing skips). Two unrelated lowering-trace failures reproduced with pre-migration compiler sources; release stabilization now verifies call contracts without stale bound-node identity assertions.

- Centralize compiler-known Result case names and legacy failure-case resolution in internal ResultFacts, keeping payload member names independent.

- Rename Raven.Core Result.Error to Result.Failure, retaining Ok for the common success path. The failure state carries an error payload; MapError, UnwrapError and diagnostic interfaces keep their names. Update propagation, conditional access, inferred/explicit entry-point emission, analyzer messages and samples. Compiler recognition retains legacy Error-shaped results, but source/metadata consumers must migrate and rebuild; tagged JSON now writes the Failure case. Fix top-level Result inference before full diagnostic binding. 188 focused compiler tests pass; main Raven.Core passes 84 tests. Optional naming is a separate subsequent migration.

- Recognize `System.Diagnostics.ConditionalAttribute`: caller symbols control call omission before argument/receiver evaluation, including precompiled methods; retain semantic binding and method metadata. Validate declarations and delegate conversions, and conditionally emit attribute applications. See `docs/compiler/conditional-methods.md` for the shared compiler contract and validation scope.
- Preserve expression-bodied property getter identity when declarations are rebound, preventing duplicate accessor declarations on unions.

- Preserve inherited virtual slots for abstract overrides, including authored `ToString` on closed record hierarchies. Calls through Object, the abstract base and interpolation now dispatch to the derived implementation. Supply the synthesized zero-parameter Deconstruct body for empty records, including closed bases and parameterless cases, so body consumers do not fall back to binding a type declaration as executable code. Add executed coverage for nested closed record cases, exhaustive deconstruction patterns and Object display; 51 focused hierarchy/record tests pass.

## 0.1.15 - 2026-10-22

### Breaking changes

- Range endpoints are now consistent: `..` excludes the end and `..=` includes
  it. Replace the removed `..<` spelling with `..`, and use `..=` where an
  inclusive endpoint is intended. Sequence spreads use `...`.
- Invalid built-in numeric constant overflow and integer/decimal division by
  zero now produce diagnostics. Use explicit `unchecked` for intentional
  fixed-width constant wrapping.
- Interface variance conversions require compatible reference conversions;
  boxing and nullable-reference narrowing are rejected.

### Highlights

- Add checked expressions, statement blocks, conversions and operators, plus
  truth operators and instance compound/increment operators.
- Improve async cleanup and capture analysis, record equality and copying,
  positional patterns, generic unions, pointer conversions and pointer defaults.
- Improve editor workspace reloads, inlay requests, union hovers and extension
  API documentation.

- **2026-10-22:** Preserve attributes on a field following an uninitialized field: a newline followed by an attribute list no longer becomes an array rank on the preceding type. Valid multiline array ranks still parse. The attribute/field/array group passes 49 tests.

- **2026-10-22:** Preserve unmanaged pointer types for explicit and target-typed default values and emit a native-sized zero address. Do not apply managed-reference nullability to pointers. Add semantic and .NET execution regressions through void-pointer arguments; existing reference default semantics and Runtime Contracts remain unchanged. All 47 focused pointer/default tests pass on .NET 11.

- **2026-10-21:** Add the default-enabled ParseOptions.EnableCharKeyword capability. Disabling it lexes char as an ordinary identifier; snapshots, option equivalence and preprocessor-option copies retain the setting. Four focused parsing/completion tests pass. Completion honors the capability without escaping a disabled keyword. Ordinary .NET parsing is unchanged; target drivers must select the alternate policy explicitly.

- **2026-10-21:** Classify explicit unmanaged pointer reinterpretation and implicit pointer-to-void erasure through ordinary pointer conversions. Address bits are preserved; no ownership, bounds or lifetime is acquired. All 35 focused pointer semantic/codegen tests pass, including execution through void and byte pointer casts.

- **2026-10-21:** Preserve derived record state in base-typed and interface equality/operator calls through ordinary virtual Object.Equals dispatch. Generated class Object.Equals requires matching runtime types, and inherited positional properties participate in display, equality and hashing. Generated copy constructors also mark required members initialized, including inherited state. The .NET runtime regression previously failed; it and 37 record semantic tests now pass, including an explicit derived-record copy.

- **2026-10-21:** Report RAV0111 for a record-class primary constructor with a single self-typed parameter, including nullable and generic spellings. Nullable reference annotations no longer create a duplicate generated copy-constructor signature. This follows C# CS8910 rather than silently changing copy semantics. All 37 focused record semantic tests pass.

- **2026-10-21:** Traverse object construction, initializer entries and union-case payload arguments in the shared bound-tree walker so lambda capture analysis retains outer locals used inside construction, including conversions and nested expressions/calls. Add semantic and emitted .NET regressions. No Runtime Contract, metadata or closure ABI change.

- **2026-10-21:** Bind expanded array `params` arguments for indexers, including extension indexers, while retaining explicit array arguments and preferring applicable normal-form overloads. Reuse ordinary collection lowering for the packed argument array. Add emitted .NET regression coverage; no Runtime Contract or metadata encoding change.

- **2026-10-21:** Unify named positional declarations with deconstruction: irrefutable named bindings may omit else, while refutable named declarations report RAV1620. Resolve inherited accessible Deconstruct members for named and unnamed forms. Qualified read-only static members are evaluated equality patterns, not compile-time constants. Correct synthesized typed/Object equality bodies for record structs exposed by value-pattern execution. Add semantic and execution coverage for value/reference records, base/object narrowing, null, mismatches and equality; ordinary .NET behavior is the baseline for native integration. All 88 focused semantic/execution tests pass.

- **2026-10-21:** Evaluate qualified imported constant fields through the same typed constant evaluator as direct field access. Preserve Int32, Single and Double literal values in dependent constants, including NaN and infinity; no Runtime Contract or metadata change.

- **2026-10-20:** Analyze return expressions before checking out-parameter assignment at normal exit. Generic direct calls can forward out storage while producing a return value; short-circuit calls still require assignment on every path. Share the return statement/expression analysis and add runtime/diagnostic regressions. No Runtime Contract configuration or metadata change.

- **2026-10-19:** Add ordinary .NET regression coverage for logical-value pattern assignment/short-circuiting and Result propagation inside string equality after completed or pending awaits. All 14 focused tests pass on main without an emitter change; the corresponding neoCLR portable-planner fixes remain target-line changes. Three additional nullable-union payload cases (null, string and boxed integer) also pass, including narrowed string patterns; no main emitter change is required. No Runtime Contract, semantic-model or metadata change.

- **2026-10-17:** Preserve unresolved generic overload candidates in available invocation return-type queries. Cold local/type queries now defer to authoritative binding instead of choosing a unit-returning overload merely because its return type is already concrete. This keeps callback results such as `Task.Run(() => 41)` consistent across query order and editor inlays. No Runtime Contract or metadata change.

- **2026-10-17:** Apply watched-file output-directory exclusions relative to the opened workspace. Projects opened beneath target/artifacts now reload their own configuration changes while generated descendants remain excluded. No Runtime Contract or metadata change.

- **2026-10-17:** Preserve open-document membership when a failed project reload restores the last successful workspace. Subsequent successful reloads retain unsaved source text and refresh diagnostics for those documents. Validate failure/recovery and repeated imported-property edits; no Runtime Contract or emitted metadata change.

- **2026-10-17:** Match source metadata type names by exact generic arity, including nested types. A nongeneric lookup no longer selects a same-named generic declaration or falls back to one when the nongeneric type is absent. Qualified expression binding separately resolves a unique open generic definition so contextual union cases such as `Example.Maybe.None()` retain argument inference. Qualified type expressions used by case patterns share that lookup, preventing silently unresolved generic union case patterns.

- **2026-10-17:** Treat native-integer/integral conversions as built-in numeric conversions, including platform-independent implicit widening. Preserve source signedness in CLI native-width conversion and widening; validate classification without user-defined operators and checked negative-to-nuint overflow. Target-typed native literals and floating-point/decimal native-integer conversion completeness remain outside this slice.

- **2026-10-17:** Align documentation syntax highlighting with the editor grammar for `checked` and `unchecked`; restore the VS Code package synchronization check.

- **2026-10-16:** Preserve qualified static field and property mutation without capturing a type name as a runtime receiver. Checked compound assignments retain normal storage and overflow semantics; no Runtime Contract change.

- **2026-10-16:** Materialize evaluated built-in numeric binary constants during lowering so valid unchecked division and remainder do not acquire runtime faults; preserve semantic operation shape. Evaluate arithmetic parameter defaults with the resolved typed evaluator, retaining emitted default values and compile-time overflow diagnostics. Extend typed constant evaluation to integer/decimal/floating division and remainder, integral bitwise operations, complement and masked shifts. Diagnose constant integer/decimal zero divisors with RAV0375; preserve unchecked wrapping and checked shift semantics. Diagnose overflow in resolved fixed-width constant addition/subtraction/multiplication, negation and numeric casts with RAV0374; default to checked constants and preserve explicit unchecked wrapping. Evaluate const local/field dependencies without executing user-defined operators. Add checked/unchecked statement blocks with lexical scope, normal control flow and nested-function isolation. Support checked compound assignments and increment/decrement, including checked overload selection, small-integer write-back and unchanged storage on built-in overflow. Preserve single evaluation of mutation locations and discarded checked-expression emission. Nullable/pointer checked mutations remain diagnosed; no Runtime Contract switch.

- **2026-10-16:** Support checked numeric casts and checked explicit conversion selection, including imported pairs, signed/unsigned range checks and floating-to-integer overflow. Preserve checked context through lowering and expose IConversionOperation.IsChecked; numeric expression trees use ConvertChecked. Nullable/pointer checked casts and checked user-defined conversion trees remain diagnosed. Correct floating/decimal-to-integral classification and distinguish conversion declarations by their return type while retaining duplicate rejection. No Runtime Contract switch; native emission is validated separately.

- **2026-10-16:** Add Raven.Core `IDictionary<K,V>.Entry(key)` with reusable live MapEntry lookup, insertion and synchronous transformation helpers. Specify callback reentry, failure and non-atomic behavior. Add HashSet/SortedSet GetOrInsert preserving the stored equivalent value; arbitrary ISet lacks the canonical lookup contract. Validate focused .NET 10 binding/runtime tests. No compiler or Runtime Contract change; neoCLR's MutableMap/MutableSet extensions are maintained separately.

- **2026-10-16:** Add checked operator declarations (`func checked`) with standard .NET metadata names, matching ordinary-counterpart validation and distinct source/imported symbols, including checked explicit conversions. Support arithmetic, explicit conversion and supported instance compound/increment forms; diagnose unsupported forms. Add checked/unchecked parenthesized expressions, runtime overflow checks for integer binary +, - and *, and checked binary overload selection with ordinary fallback only when no checked candidate applies. Preserve nested context precedence and diagnose unimplemented checked conversions, mutation operations and lifted/pointer arithmetic. Support checked signed integer unary negation and checked unary overload lookup with ordinary fallback, preserve floating-point negation and small-integer promotion, expose IUnaryOperation.IsChecked, and lower checked unary expression trees to .NET NegateChecked. Checked binary expression trees remain follow-up work; ordinary expressions retain their behavior. Route operator arrow bodies through normal method-body lowering to prevent invalid IL for unit block expressions. No Runtime Contract switch.

- **2026-10-16:** Add paired static `true`/`false` overloads with standard metadata names and use them in if/while conditions and short-circuit `&&`/`||` (including `and`/`or`). Evaluate the left operand once and invoke `&`/`|` only when required. Reject direct logical operator declarations; migrate to bitwise operators plus a truth pair. Give `func !(...)` operator declarations precedence over bang macros in member position, restoring logical-not declarations. Preserve member access on parenthesized bitwise expressions and prevent relational/logical chains from being misread as generic type arguments. No Runtime Contract switch.

- **2026-10-16:** Add explicit instance compound operators for `+=`, `-=`, `*=`, `/=`, `&=`, `|=` and `^=` on classes and structs. Applicable operators mutate writable variables before binary fallback; property/indexer and event behavior remains separate. Emit/import standard special-name instance methods, correct the missing special-name flag on existing operator methods and preserve addresses for struct-array instance calls, preserve unit-valued assignment semantics, and diagnose invalid declarations. No Runtime Contract switch; native execution is qualified separately. Extend support to `%=` / `<<=` / `>>=` / `>>>=` and binary zero-filling `>>>` with standard metadata names, semantic operation kinds and editor tokens. Preserve nested generic closing brackets, int shift counts for wide operands and small-integer shift storage. Add parameterless instance `++`/`--` with standard metadata names, prefix results and discarded-postfix dispatch; consumed postfix and accessor targets retain static fallback. Preserve single evaluation of prefix results and separate newline prefix operators from preceding expressions. Checked/extension/interface/virtual variants remain follow-up work.

- **2026-10-16:** Parse function types in type and capture patterns, including `if obj is () -> T { }` and function-signature match arms. Preserve positional patterns; ordinary .NET tests use standard delegates and scoped generic parameters. No new Runtime Contract setting or conversion rule.

- **2026-10-16:** Preserve nullable reference direction in interface variance. Accept safe covariant/contravariant nullable reference views and reject views that remove a possible null; value boxing stays excluded. No Runtime Contract or emitted metadata change.

- **2026-10-16:** Render declared interface variance in RavenDoc signatures and honor IncludeVariance in named-type symbol display. Constructed type arguments remain unannotated; no Runtime Contract or emitted metadata change.

- **2026-10-16:** Require identity or reference conversions for interface variance compatibility. Reject boxing and unconstrained type arguments while retaining exact value-type arguments; align semantic interface checks with .NET variance rules.

- **2026-10-15:** Make range endpoints consistent: `..` excludes the end and `..=` includes it in loops, collections, patterns and .NET slices/stored Range values. Remove `..<`, migrate owned consumers and expose optional EqualsToken in range syntax nodes. Inclusive .NET endpoints use checked Index conversion; no Runtime Contract switch is required. Rename the sequence prefix slot to OperatorToken because it accepts both `..` and `...`; spread nodes use DotDotDotToken and default to `...`. Distinguish ranges, slices, sequence segments/rest patterns, spreads and progressions in the language/compiler documentation. Native neoCLR lowering is qualified separately. Stop signed int/long loop and comprehension advancement before overflow, including async loops after await, preserving break/continue semantics. Other numeric domains and stored-interval enumeration remain unchanged.

- **2026-10-15:** Propose consistent range endpoints across .NET and neoCLR, nominal generic bounds, explicit ordering/stepping capabilities and overflow-safe integer progressions. Record the author-directed coordinated migration without a compatibility mode; compiler behavior and Runtime Contract configuration are unchanged. Structural-type work remains parked.

- **2026-10-15:** Support exact-alternative widening and reordering between ordinary .NET ad-hoc union carriers, evaluating the source once and preserving payload identity and inactive defaults from .NET callers. Overload comparison now considers these conversions, preferring strict subsets and diagnosing incomparable overlaps in either declaration order. Named unions retain nominal identity; per-alternative numeric/reference transformations remain unsupported. No Runtime Contract setting is required.

- **2026-10-15:** Preserve complete type identity when checking duplicate match patterns. Distinct closed generic class, struct, nested and imported types remain reachable; repeating the same closed type still reports an unreachable arm. Use the shared symbol comparer instead of erasing generic arguments. No Runtime Contract or emission change.

- **2026-10-14:** Resolve hover on each ad-hoc union alternative independently inside nested generic type arguments, preserving its own type and range. Render separator hovers through compiler symbol display and keep generic arguments compact. Source/imported alternatives pass cold and post-diagnostics checks; no Runtime Contract or emission change.

- **2026-10-14:** Keep ad-hoc unions structural in `ToDisplayString`, including declaration formats: `A | B` receives no nominal union keyword or case expansion. Named union alternatives and generic arguments remain compact; nominal declarations retain opt-in case display. No Runtime Contract, semantic identity or emission change.

- **2026-10-14:** Watch imported MSBuild `.props` and `.targets` files explicitly in the VS Code client so configuration-only edits and restoration can trigger workspace reload without an unrelated source edit. No compiler or Runtime Contract change.

- **2026-10-14:** Scope VS Code inlay request supersession to the document version and requested range. Concurrent visible ranges no longer cancel one another and clear valid hints. Discard stale/cancelled results and release completed request tracking; no compiler or Runtime Contract change.

- **2026-10-13:** Normalize synthesized propagation error conversions in shared lowering, including injection into ad-hoc union alternatives. Preserve ordinary .NET execution and reject unrelated errors; add success/both-error/early-return coverage. Document ad-hoc error unions on the website as an alternative to converter-only aggregation, while preferring domain error types or nominal unions for many public APIs. neoCLR uses a matching temporary nominal carrier library pending native structural union values. Bind inline ad-hoc unions in generic constructor and method type arguments, including nested generic types, using ordinary type binding. Add execution regressions for both alternatives; no alias or Runtime Contract setting is required.

- **2026-10-12:** Defer async return validation for unresolved namespace-function
  signature skeletons until full binding. Forward-declared generic result types
  no longer leave a false RAV2704 on targets without a non-generic Task fallback;
  resolved invalid return types and unknown names still receive diagnostics.

- **2026-10-12:** Fix method-group overload applicability against unrelated named
  parameter types. Classify the natural function type rather than the placeholder
  error type, preserving function-to-Object conversion and delegate signature checks.
  This removes false constructor ambiguity exposed by collection copy overloads;
  ordinary .NET semantics and Runtime Contract configuration remain unchanged.

- **2026-10-12:** Fix Int32 literal patterns against Int64 subjects in .NET
  emission. Compare values at Int64 width instead of using differently typed
  boxed Object.Equals; preserve mismatches with identical low 32 bits. Add
  focused runtime regressions. No Runtime Contract or semantic API change.

- **2026-10-12:** Normalize expression-position returns through async completion
  lowering, including early returns inside match arms. This preserves existing
  .NET behavior while preventing portable backends from treating an async result
  as a value returned by void MoveNext. Five focused .NET execution cases pass,
  covering both already-completed and pending awaited operations.

- **2026-10-12:** Resolve synthesized top-level async entrypoint Task types across
  compilation references rather than searching only declarations in the application
  assembly. Preserve Task/Task<int> signatures and wait for asynchronous top-level
  work through the normal .NET entry bridge, and prepare top-level functions before
  their calls are emitted in the synthesized async body. Target-owned Main
  adaptation is unchanged.

- **2026-10-12:** Traverse unary operands in bound-tree analyses so awaits inside
  expressions such as `!(await gate)` retain `use` resources across suspension.
  Fix invalid .NET state-machine code and missing native resource capture without
  changing Runtime Contracts or metadata. Cover completed and suspended Boolean
  results with exactly-once cleanup checks.

- **2026-10-12:** RavenDoc includes protected and protected-internal subclass
  contracts in member pages and cross-references, including constructors. Private,
  internal and private-protected members remain excluded. Suppress extension
  accessor implementation methods from receiver pages, retaining the linked
  property/indexer instead of broken duplicate getter links.

- **2026-10-12:** Allow explicit `self` initialization of readonly stored members
  and getter-only auto-properties in generic constructors. Check the source property
  definition through substitution while retaining own-constructor/self restrictions.
  Verify binding and .NET execution with scalar/reference values; no Runtime Contract
  or metadata-format change is required.

- **2026-10-11:** Avoid the awaitless/synchronous warning for generator bodies
  using the explicit runtime generator capability: yield is a suspension boundary.
  Preserve the warning for ordinary awaitless Task methods and default .NET behavior.

- **2026-10-11:** Add an explicit backend capability for binding generator bodies
  against selected async iteration interfaces, including namespace functions and
  async yield delegation. Ordinary .NET defaults remain unchanged; the capability
  requires a target-specific producer backend and does not itself enable emission.

- **2026-10-11:** Preserve labelled break/continue targets when lowering `await for`.
  Labels now remain on the advancement loop inside its cleanup scope, so labelled
  exits await disposal and labelled continuation advances the iterator.

- **2026-10-11:** Add explicit asynchronous iteration selection to RuntimeIterationContract.
  Alternative nominal async iterable/iterator interfaces now bind in `await for`,
  with Boolean awaited advancement and required void/unit asynchronous disposal.
  Preserve default .NET binding and diagnose invalid selected contracts without
  fallback. This consumption contract does not enable alternative generator synthesis.

- **2026-10-11:** Fix synchronous `for` loops containing `await`: preserve iteration
  state, mutate saved value-type enumerators by address, and dispose iterators on
  completion, cancellation, faults and outward loop exits, without disposing on
  suspension. Include jump-exit cleanup for hoisted scoped resources, clearing
  disposed fields before later completion/cancellation cleanup, including transfers
  to enclosing `while`/`loop` statements. Remove the blanket
  RAV2712 cancellation-policy rejection. Existing
  awaiter-protocol and ref-safety checks remain. This is a shared compiler fix;
  neoCLR retained-body/native qualification is recorded separately.

- **2026-10-11:** Fix recursive compilation-unit binding when a property getter or
  initializer calls an attributed function in a later namespace in the same file.
  Preserve attribute diagnostics while reusing the in-progress declaration scope;
  no Runtime Contract, metadata encoding or async lowering changes.
  Record the author's direction to retain separate main and neoCLR compiler lines;
  shared fix qualification does not imply native bundle qualification.

- **2026-10-11:** Document ordinary Raven await compatibility with neoCLR runtime
  suspension through a source-local adapter and readiness bridge. Generated state
  machines remain; separate intrinsic declarations avoid the native bundle's binding
  cycle pending integration of the shared compiler fix above.
  No compiler lowering/default or public awaiter-type change is made.

- **2026-10-11:** Document retained/shared outcomes and guarded terminal-handle release
  in neoCLR's private runtime-async bridge. Explicit handle cleanup is temporary,
  not a public Task disposal contract; compiler lowering/defaults remain unchanged.

- **2026-10-11:** Document neoCLR's private eager async-body invocation bridge and
  the separate body/Task outcome contract needed before target await lowering.
  No compiler capability, Runtime Contract option or default is changed.

- **2026-10-11:** Document neoCLR's independently resumed interpreter activation POC
  and the author-directed goal of default Raven runtime await after stability and
  comparative qualification. Compiler lowering, configuration and defaults are unchanged.

- **2026-10-11:** Document neoCLR's private operation-wait interpreter POC, its
  source-local service signatures, retained-frame ownership and target limitations.
  Record a deferred attributed-intrinsic property-initializer binding recursion;
  compiler lowering and Runtime Contract configuration remain unchanged.

- **2026-10-11:** Document the private neoCLR interpreter frame-yield probe and the
  boundary between future target await intent and runtime activation ownership.
  CLR AsyncHelpers lowering and Runtime Contract configuration remain unchanged;
  this documentation does not introduce compiler or native suspension support.

- **2026-10-11:** Document neoCLR's runtime-owned dormant continuation registration
  bridge and its one-shot activation/cancellation semantics. Task/Promise keep their
  operation/producer roles; compiler configuration and lowering are unchanged.

- **2026-10-11:** Document neoCLR's captured invocation destination bridge: exact
  InternalCall capture/submit forms, non-owning identity and rejection of foreign or
  expired scopes. Runtime Contract settings and compiler lowering are unchanged;
  cross-invocation routing and public Task migration remain runtime follow-ups.

- **2026-10-11:** Document neoCLR's runtime-backed Scheduler projection experiment:
  existing InternalCall/delegate emission and generated async state machines remain
  valid, with no new Runtime Contract option or shared compiler behavior. Record the
  temporary admission acknowledgment, owning layers and reported cross-mode evidence;
  public Scheduler and runtime suspension are not claimed as implemented Raven features.

- **2026-10-11:** Preserve pattern bindings declared by `let … else` across `await` in the shared async lowering. A focused .NET regression covers both successful extraction and the failure branch. The fix conservatively hoists these bindings into private state-machine fields; no public contract changes.

- **2026-10-11:** Support instance extension indexers with generic receivers,
  getter/setter blocks and getter-only arrow bodies. Resolve instance indexers
  first, enforce setter accessibility, and preserve Index/Range overloads when
  importing .NET metadata. Compound extension-indexer assignments evaluate the
  receiver and indices once. Semantic and operation APIs expose the logical
  indexer without the receiver parameter. Static extension indexers remain
  unsupported; Runtime Contract configuration is unchanged. Native backend
  qualification is a separate integration step. Preserve source XML/Markdown
  documentation on synthesized extension-indexer symbols and use the emitted
  nongeneric extension-container identity in type/property documentation IDs.

- **2026-10-10:** Preserve the original instance receiver for base calls in async
  methods, including after suspension. Keep direct base dispatch rather than
  invoking an override on the state machine receiver. Fix applies to ordinary .NET
  and shared lowering; no Runtime Contract configuration changes.

- **2026-10-10:** Unqualified member lookup now suppresses overridden base method
  declarations while preserving distinct inherited overloads. Generic-base calls
  select the same override as explicit self calls. No Runtime Contract setting or
  target-specific mapping changes; ordinary .NET and native targets share the fix.

- **2026-10-10:** Preserve Int32 storage in bitwise attribute constants, including
  combined enum flags. The shared semantic API now returns an Int32 value instead
  of an Int64 accumulator, allowing strict native metadata writers to encode
  combined AttributeUsage targets. Ordinary .NET target selection is unchanged.

- **2026-10-10:** Honor source and CLI InternalsVisibleTo assembly grants in the
  shared accessibility checker. Named friends may use internal types and members;
  private, protected-combination and public-signature restrictions remain. Grants
  are one-way and non-transitive, with full-public-key matching and no token/name
  fallback for malformed or qualified identities. Existing .NET attribute emission
  and Runtime Contract settings are unchanged. Native assembly grant retention and
  neoCLR runtime enforcement remain explicit integration gaps. Cache both granted
  and denied access per immutable assembly-symbol pair using weak keys; repeated
  internal-member checks avoid attribute scans, identity parsing and allocation.

- **2026-10-09:** Present instance extension declarations without CLR carrier
  static modifiers or receiver parameters. Distinguish static extensions with an
  SE badge in both receiver and extension member lists, while keeping ordinary
  static S and instance extension E markers. Configure the Raven website’s core
  and compiler extension namespaces so applicable members appear on receiver pages.
  Generic pages also expose constrained and specialized extensions, including
  Option and Result operations, with their receiver and constraints visible. These entries participate in the
  same member list, grouping controls, compact signature style and extension toggle
  as ordinary members; receiver constraints appear in the applicability note.
  Exclude extension members whose containing types are not public from receiver
  listings, including specialized generic entries.

- **2026-10-09:** Show the first five derived/implementing type or derived-interface
  relationships, with a keyboard-accessible Show more/Show less disclosure for
  longer lists. Short lists remain fully visible and every link remains in the page.

- **2026-10-09:** Keep explicitly configured guide/reference section sidebars visible
  outside `apiNavigationRoot`, with their own article menu and current-page state.
  The API browser remains scoped to its reference pages.

- **2026-10-09:** Fix SDK packaging under Git Bash on Windows by passing the
  macro build's compiler-host property as a Windows path. Ordinary .NET and
  neoCLR SDK packaging share this correction; Unix paths are unchanged.

- **2026-10-09:** Link to neoCLR from the website homepage and project overview,
  identifying its runtime/native-compilation integration as experimental while
  retaining .NET as Raven’s current official target.

- **2026-10-09:** Guard Raven’s .NET type-extension API presentation in website
  browser checks, including receiver/type-parameter order, namespace/assembly
  labels, and light/dark mobile layouts. Refresh the theme-test DOM mock and run
  its navigation-fallback check in the website workflow. Keep long API declarations
  clear of the Copy button at mobile widths.

- **2026-10-09:** Place type-extension receiver information before type parameters
  and remarks, following the introduction.

- **2026-10-09:** Give extension receivers a dedicated section, linking named type
  components independently and documented parameters to the type-parameter section.
  Module/namespace pages group Type extensions separately and show their receivers.
  Page labels and icon tooltips use Type extension.

- **2026-10-09:** Distinguish RavenDoc extension containers from static classes with a
  dedicated icon, receiver-aware declarations and linked receiver types. Preserve
  ordinary static classes and list all receivers for containers extending several types.

- **2026-10-09:** Use the existing member icons for API sidebar functions and constants,
  including metadata-loaded members, and group namespace/module constants under
  Constants instead of Members. Ordinary fields retain a separate Fields group;
  reference URLs and compiler/runtime semantics are unchanged.

- **2026-10-08:** Keep metadata types resolved during incomplete source declarations
  out of the canonical and namespace-scoped lookup caches. A later namespace import
  now selects the source declaration instead of an earlier metadata duplicate,
  preserving same-assembly access to internal members. Validate 16 focused symbol
  lookup tests and neoCLR's TaskQueue.Current library-bootstrap reproduction.

- **2026-10-08:** Preserve ordinary invocation conversions and parameter-array
  mapping in synthesized String.Concat calls for interpolation and string addition.
  Portable emission now receives explicit boxing when an Object parameter is selected;
  overload selection and Runtime Contract defaults are unchanged. Validate 11 focused
  interpolation and string error-recovery tests, including emitted .NET execution,
  null text and left-to-right evaluation, on main and the native integration branch.

- **2026-10-08:** Keep source-assembly metadata lookup within that assembly and
  route namespace-qualified expression types through compilation-level type selection.
  This prevents reference enumeration order from choosing a competing declaration;
  qualified calls share source precedence and configured target providers with type lookup.
  Keep closure Object resolution at compilation scope. Add ordinary .NET regression
  coverage independent of the neoCLR integration. Validate 22 focused lookup,
  type-resolution and closure tests on this branch. Also normalize namespace-imported
  type candidates through the same lookup; cover qualified, wildcard-imported and
  explicitly imported calls with both reference orders. Validate 68 focused import,
  namespace, alias and lookup tests on both compiler branches.

### Fixes

- RavenDoc shared API navigation drawers fill the mobile viewport instead of inheriting the shorter desktop sidebar height.

## 0.1.14 - 2026-10-07

### Breaking changes

- Compiler API consumers must rebuild for the target-boundary changes. The
  public `TypeSymbolExtensions.GetClrType` adapter was removed; semantic symbols
  no longer provide this host/metadata conversion path. See
  [Runtime Contracts](docs/compiler/runtime-contracts.md).

### Highlights

- Parameter deconstruction in named functions and lambdas, including nominal
  and explicit property patterns, with preserved metadata and editor display.
- Compiler fixes for propagation evaluation order, generic/async capture identity,
  unsigned arithmetic, interface contracts, union cases, and imported members.
- Explicit target platform and runtime contracts, with an experimental neoCLR
  CLI preset. Ordinary .NET behavior remains the default; native structural
  Function work is not part of this release.
- RavenDoc replaces DocFX for the Raven website, combining authored content and
  library APIs with configurable navigation, search, copy controls and themes.

### Detailed changes

- Avoid shared-sidebar flicker by reserving its space, suppressing the temporary fallback during loading, and caching versioned navigation per browser tab. Keep fallback access when scripts or requests fail.

- Optionally share RavenDoc API navigation trees across pages (`sharedApiNavigation: true`, disabled by default) instead of duplicating them in every HTML file. Preserve namespace navigation without JavaScript and full filtering when the shared tree loads.

- Preserve complete namespace names when matching metadata types to source declarations, including nested generic C# types.

- RavenDoc maps C# declarations to GitHub source files for assembly inputs, including partial types. Nested types remain on containing-type pages instead of expanding the API sidebar.

- RavenDoc resolves type and authored cross-references between API sources, includes macro parameter/return contracts, and supports grouped assembly inputs with a shared namespace tree and preserved assembly identities. Raven adds Compiler APIs alongside Core extensions and Macros.

- RavenDoc identifies static classes and extension containers in signatures and omits their inheritance relationships and inherited-member controls. Ordinary instance-type inheritance remains visible.

- Preserve `unit` payloads in .NET 11 runtime-async Task/ValueTask returns,
  including bare, implicit, arrow and try/finally returns. Discard awaited
  payloads correctly in statement position. Extend runtime regressions and the
  framework-matrix sample; ordinary unit-returning methods keep their void ABI.

- Validate async returns against the task payload, including `unit`. Bare returns
  and expression bodies in `Task<unit>` and `ValueTask<unit>` methods now produce
  a unit result consistently before and after suspension; bare returns still
  reject non-unit payloads. Non-generic task behavior is unchanged.

- Resolve generic case member owners using the emitted type's arity. Hoisted
  sealed-hierarchy cases no longer include phantom enclosing arguments in calls
  or synthesized record formatting. Preserve enclosing arguments for ordinary
  nested types; add runtime regressions and a representative IL-verified sample.

- Infer synchronous lambda results from `match` arms and block returns before
  fixing an unresolved generic method result parameter. Preserve lexical generic
  targets and query-order consistency. Update the list-deconstruction sample to
  handle empty rows, and make the NanoFramework metadata gate prepare its own
  references independently of test order.

- Make compiler-driver sample gates prepare MSBuild references, including build-only source generators, before compilation so validation works in fresh checkouts.

- RavenDoc supports configurable GitHub repositories per site or API source, with declaration-based Raven source-file links for metadata references. Assembly identity remains visible; unmatched types do not receive guessed source links.

- **2026-10-07:** Keep RavenDoc copy controls pinned to the visible code sample
  while code scrolls horizontally. Collapse the main navbar into a three-dot
  disclosure on mobile/tablet screens, with theme and search controls alongside.
  Preserve desktop links and keyboard, Escape and outside-click navigation.

- **2026-10-07:** Preserve heap async state across pending awaits when assigning
  hoisted locals. Reload stable self/base field receivers after control transfers
  instead of caching them in emitter locals that resume dispatch skips. Keep
  side-effecting receiver evaluation order; validate Debug/Release heap and value
  state machines and reference-field early returns. Runtime Contract settings and
  CLI bridge encodings are unchanged.

- **2026-10-07:** Keep wide comparison and API tables inside mobile articles with
  horizontal scrolling, including platforms whose fonts have wider metrics.

- **2026-10-07:** Support explicit navigation section boundaries using conventional
  directory TOCs and configurable sidebar titles. Give Getting started and Language
  reference separate stable hierarchies matching the Raven navbar destinations.

- **2026-10-07:** Add configurable site-wide article navigation and use it for Raven.
  Organize guides, applications, tools, libraries, reference topics and project
  information in one persistent hierarchy instead of switching sidebars by folder.

- **2026-10-07:** Keep article navigation sections collapsible with native keyboard
  controls, automatically opening the section containing the current page.
  Preserve automatic library links when a site has no authored menu.

- **2026-10-07:** Use configured API source titles for overview headings as well as
  navigation, with `apiTitle` available for single-source sites. Label Raven APIs
  Core extensions and Macros while retaining assembly filenames in symbol details.

- **2026-10-07:** Scale Raven landing-page gutters, hero spacing and section gaps
  with viewport size, avoid doubled code padding, and compact the hero on shorter
  desktop windows while preserving the stacked mobile layout. Keep theme/search
  controls beside the brand on narrow screens to reduce header height.

- **2026-10-07:** Give authored articles a compact documentation sidebar with
  section headings, direct links and current-page highlighting. Keep the API
  symbol tree on reference pages and avoid duplicating top-navbar links.

- **2026-10-07:** Include explicitly documented compile-time macros and their
  namespaces in RavenDoc navigation and cross-reference indexing, restoring the
  Raven.Macros sidebar when macros belong to a separate compilation partition.

- **2026-10-07:** Integrate Raven.Core and Raven.Macros into the main RavenDoc
  site configuration and shared Raven header, branding and navigation. Support
  multiple API inputs with disjoint output paths, shared article cross-references
  and one search index; preserve existing library URLs. Show Raven namespaces
  flat and float copy controls without adding space above code or signatures.

- **2026-10-07:** Add search controls only to the site header, preserving API hero
  headers without duplicate IDs. Derive untitled article/browser/search labels from
  their first heading rather than the Markdown filename.

- **2026-10-07:** Add library namespace overviews and point website links to
  unpublished compiler design records at their repository sources. Preserve
  System namespace comments when the compiler creates its unit-type namespace.

- **2026-10-07:** Preserve namespace documentation on canonical source and merged
  namespace symbols, export/import `N:` comments through Markdown/XML sidecars,
  and render authored namespace additions in RavenDoc. No target contract or IL change.

- **2026-10-07:** List public nested types and their members when RavenDoc selects
  an outer type, under an explicit Nested types heading. Keep union cases separate.

- **2026-10-07:** Add optional RavenDoc code-copy buttons, preserving sample
  whitespace and reporting clipboard success/failure accessibly.

- **2026-10-07:** Add configurable RavenDoc site-wide search for authored pages
  and API references, with a navbar icon, retained queries, local ranked results
  and combined-site indexing.

- **2026-10-07:** Publish the entire Raven website with RavenDoc, preserving article
  and library API URLs, landing-page design, section navigation and playground
  examples. Remove the DocFX tool and configuration; expose API references in the header.

- **2026-10-07:** Correct the unit-contract diagnostic regression test to match the
  existing public empty non-void value-type requirement. Compiler behavior is unchanged.

- **2026-10-05:** Render function callbacks as arrow signatures in RavenDoc member
  lists and parameter tables, preserving links within generic callback results.
  Keep nominal delegate declarations named and parameter names unbroken in tables.
  This is presentation-only; target contracts, metadata and execution are unchanged.

- **2026-10-05:** Restore imported union-case documentation from XML/Markdown
  sidecars authored against CLI carrier identities, while preferring logical case
  documentation when supplied. This fixes missing case summaries in RavenDoc and
  editor help without changing union semantics.

- **2026-10-05:** Resolve a union's own cases lexically inside its members, including
  while replacing a legacy bootstrap declaration. Cold semantic queries and ordinary
  emission agree; unrelated case imports and return-type diagnostics keep their rules.
  Replace a stale constructor statement-count test with observable case/payload execution.

- **2026-10-05:** Keep reference field assignment receivers off the evaluation stack
  while a right-hand-side block can return. Preserve receiver-first, once-only
  evaluation and the selected object across RHS side effects; ordinary .NET execution
  no longer fails with InvalidProgramException. No target or Runtime Contract change.

- **2026-10-05:** Preserve receiver and value-argument evaluation order when Result
  propagation exits a call early. Hoist supported call operands before residual
  returns; .NET propagation and runtime-contract regression tests pass.

- **2026-10-05:** Lower nested propagation through its normal visitor dispatch and
  spill propagation in if conditions into statement-level checks. Logical AND/OR
  preserve short-circuit evaluation, one-time effects and early residual returns;
  ordinary .NET execution remains unchanged. No metadata or runtime contract change.

- **2026-10-04:** Normalize propagation in conditional value initializers through
  shared lowering, preserving branch selection, side effects and early error returns.
  Disposal scopes and arbitrary argument spilling remain outside this bounded change.

- **2026-10-04:** Normalize propagation in local assignment right-hand sides through
  shared lowering, preserving once-only evaluation and early failure returns. Cover
  direct and eager-binary expressions without changing target contracts or metadata.

- **2026-10-04:** Integrate the remaining independently validated compiler fixes into main;
  148 focused .NET 11 regressions pass together. Record the explicit unit-contract
  extension separately from default behavior and retire integrated local fix branches.

- **2026-10-04:** Resolve explicit base constructor calls after source members are registered and
  retain canonical constructor symbols across binder re-entry. Forward declaration
  order no longer silently drops base initialization on .NET; invalid calls reject
  before output. Add executable declaration-order and failed-publication regressions.

- **2026-10-04:** Resolve imported constructed interface method overrides using substituted
  parameter types. Explicit generic property setters now receive their required MethodImpl
  mapping and load/execute on .NET. Add a focused observable execution regression.

- **2026-10-04:** Do not cache provisional type conversions during source declaration
  binding. A query made before generic interface relationships are complete no longer
  poisons later initializer/assignment checks or makes them depend on input ordering.
  This shared semantic fix requires no Runtime Contract or target-specific policy.

- **2026-10-04:** Validate static abstract interface properties during conformance
  checking, including imported contracts. Require matching static/instance identity
  and property/accessor signatures; reject missing, instance or wrong-return-type
  implementations with RAV0330 before emission.

- **2026-10-04:** Bind primitive Single/Double unary plus and minus without requiring
  operator declarations on the reference core. Complement remains invalid for floating
  types. Focused operator and conversion regressions preserve ordinary .NET behavior.

- **2026-10-04:** Honor the explicitly selected metadata core when resolving primitive
  symbols, even when another reference declares the same System types. Keep System.Runtime
  as the default preference when no core is configured. Regression reproduced independently
  on main with ordinary .NET metadata references.

- **2026-10-04:** Avoid caching absent source array shapes during declaration lookup,
  and defer array interface caches until target declarations are complete. Imported
  vectors retain source-owned nominal interface conversions after early member access.

- **2026-10-04:** Lower propagation nested in eager binary local initializers into
  statement-level checks. Preserve left-to-right evaluation, snapshots of earlier
  operands and early failure returns. Other expression categories and short-circuit
  operators retain their existing paths; no metadata or Runtime Contract change.

- **2026-10-04:** Normalize discarded propagation statements during lowering,
  preserving once-only evaluation and early residual returns without loading the unused
  success value. Backport the general fix independently of the NeoCLR emitter;
  all six focused .NET/lowering checks pass on main.
- **2026-10-03:** Correct the struct-constraint round-trip test to distinguish written
  source flags from imported CLI flags, which include the implied constructor constraint.
  No compiler or metadata behavior changes; focused constraint checks pass.

- **2026-10-03:** Add explicit .NET source-void-to-unit mapping to RuntimeUnitContract.
  An ordinary service assembly can own the unit value; declaration/type-expression
  binding and emitted interface/MethodImpl scopes agree. CLR no-result returns and
  unconfigured/native unit behavior remain unchanged. Binary API consumers must rebuild.

- **2026-10-03:** Allow method overrides to strengthen a nullable reference return to
  the same nonnullable reference type, including Object.ToString. Retain rejection of
  weaker reference promises, unrelated types and nullable value-storage mismatches.
  This revises the previous exact-nullability binding rule independently of NeoCLR.

- **2026-10-03:** Honor the explicitly selected RuntimeUnitContract in overload argument
  validation, including generic union constructors. Unconfigured CLI void arguments remain
  rejected. The configured regression fails before the fix; focused unit-contract tests
  validate this change independently of the experimental emitter.

- **2026-10-03:** Make synthesized union bodies explicitly initialize inactive payload
  fields and assign default output before TryGetValue can return false. This completes
  the shared bound-body contract used by target emitters. Plain/generic .NET output
  clearing tests and focused union/emission regressions pass on the integration line;
  independent validation is recorded separately.

- **2026-10-03:** Preserve implicit return conversions in expression-bodied methods by
  emitting the bound return block. Static/instance generic boxing, object identity and
  null now execute correctly; ten focused tests pass independently on the main-based
  fixes branch. No experimental target, binding or Runtime Contract change is required.

- **2026-10-02:** Preserve concrete union-case targets in shared lowering: explicit carrier arguments construct the case directly, matching existing .NET emission instead of attempting a second carrier wrapper. Keep binding and Runtime Contracts unchanged. Strengthen the imported constructor regressions to call shared lowering directly before executing empty/payload results; this exposes failures previously hidden by semantic-model fallback. All 25 focused tests pass on the configured .NET 11 target.

- **2026-10-01:** Match concrete union-case parameter targets by case name before overload resolution. Imported carrier construction with None no longer selects a sibling Some constructor; retain carrier-level target typing. Sixteen Debug/Release, syntax and declaration-order regressions plus 323 surrounding tests pass.

- **2026-10-01:** Record independent regression evidence for six compiler fixes extracted from neoCLR work: 23 focused and 174 surrounding cases pass; retain broader lowering work and the unresolved Option constructor mismatch as separate candidates.

- **2026-10-01:** Include the implied default-constructor flag in CLR metadata for struct constraints; preserve class and explicit new() flags.

- **2026-10-01:** Resolve source method builders through their constructed generic owner before applying method arguments, preserving independent owner/method parameter scopes and avoiding invalid CLR programs.

- **2026-10-01:** Check accessibility when qualified member expressions resolve to types; external internal types now report RAV0500 while public wrappers remain usable.

- **2026-10-01:** Reuse completed auto-property accessors and stored backing fields during repeated binding; complete forward-bound initializers without replacing field identity. Validate ordinary .NET property values, aliases and constructor initialization.

- **2026-10-01:** Allow assignment, compound assignment and increments through accessible ordinary setters on val properties, while preserving private-setter access checks and public read-only semantics.

- **2026-10-01:** Parse logical, coalescing and prefix-not expressions as complete assignment right-hand sides; retain right-associative chained assignments.

- **2026-09-30:** Keep imported signature-only parameters required when their optional
  CLI Param row is absent. Check row presence and default availability before
  interpreting null as a constant, preserving ordinary explicit and attribute-based defaults.

- **2026-09-30:** Expose resolved binary operator kind, lifting, checked arithmetic
  and operator-method facts through the public Operations API. Correct invocation
  Instance to return the bound receiver (null for static calls), rather than a
  callee method group. External IBinaryOperation implementers need the new members;
  binding and ordinary .NET/CLI emission are unchanged.

- **2026-09-30:** Preserve provider type-default facts through constructed method
  and type parameter wrappers. Wrapped struct defaults now bind and display as
  defaults instead of being treated as invalid literals.

- **2026-09-30:** Make shared arrays independent of PE symbol inheritance. Move
  CLI interface and member-shape policy into the provider; non-PE arrays consume
  their own target shape without implicit .NET collection assumptions.

- **2026-09-30:** Make parameter type-default facts provider-owned. Optional argument
  binding and symbol display no longer depend on PE parameters; preserve existing
  CLI decoding, source defaults and required-parameter behavior.

- **2026-09-30:** Move overload-priority reflection fallback into the PE provider.
  Shared overload selection consumes provider facts and preserves source/attribute
  precedence, priority grouping and constructed-method behavior. Fix metadata-only
  fallback decoding for nonvirtual/new-slot methods by avoiding unsupported base
  definition reflection when the declaration is already its own base.

- **2026-09-30:** Separate available-state parameter conversion classification
  from shared candidate ranking. Keep CLI type-name shortcuts in the PE provider
  and remove PE method checks from semantic-model invocation scoring.

- **2026-09-30:** Make lazy parameter count, type and usage queries provider-owned.
  Preserve PE decoding and semantic-model lookup behavior; keep unavailable
  provider facts from forcing full signature loading.

- **2026-09-30:** Make shallow method declaration keys provider-owned. Keep PE
  token/reflection details out of shared lookup while preserving lazy candidate
  deduplication and generic method argument distinction.

- **2026-09-30:** Move member extension receiver decoding behind a provider
  boundary. Shared lookup no longer depends on PE symbols or applies CLI marker
  parameter remapping; preserve source/CLI receiver and accessor behavior.

- **2026-09-30:** Make type-level extension discovery provider-owned, preserving
  CLI marker interpretation and constructed receiver substitution. Cover non-PE
  providers without binding attributes or loading ordinary members.

- **2026-09-30:** Make recursive nested-type discovery provider-owned, preserving
  lazy PE discovery and constructed-type declaration identity. Keep source member
  substitution as the fallback, with non-PE provider and generic-owner coverage.

- **2026-09-30:** Make namespace-member container discovery provider-owned instead
  of requiring PE symbols in shared lookup. Preserve CLI/source marker behavior,
  import filtering and strict neoCLR Fault recognition; cover non-PE containers
  in direct and merged namespaces without attribute binding.

- **2026-09-30:** Separate resolved runtime-contract validation from backend artifact
  validation. Normal and macro-plugin emission share the compiler's contract gate;
  the .NET emitter owns output-core option resolution without depending on target
  composition. Preserve supplied warnings and caller streams on validation failure.

- **2026-09-30:** Separate the selected .NET and neoCLR CLI runtime contracts while
  sharing CLI symbol mappings and validation. Route Self availability through the
  selected contract; preserve explicit marker opt-in, .NET defaults and legacy
  probe-core callback/tuple transport. Native metadata and codegen remain deferred.

- **2026-09-30:** Move metadata-session reuse validation into the .NET semantic-data
  loader, shared by .NET and the neoCLR CLI bridge. Preserve reference order when
  checking reuse so reordered duplicate assembly identities expose the new first
  reference's surface without changing earlier compilation symbols. Keep import
  mode/core checks and file revision tracking inside the loader boundary.

- **2026-09-30:** Track deferred structural Function work on Raven
  `codex/neoclr-structural-types` and neoCLR `codex/structural-types`, both based
  on their Self-integrated main branches; retire the previous integration names.

- **2026-09-30:** Gate native Self on the explicit neoCLR target and marker contract;
  reject .NET configuration before loading references or writing output. Preserve
  ordinary .NET semantic lookup. Retain inhabited unit-result transport for neoCLR's
  existing nominal delegate ABI, independently of deferred structural Function semantics.
  Allow projects to disable preset typeof mapping by explicitly clearing all three properties.
  Validate the shared integration with 107 focused tests and the compiler/core/LSP CI gate.

- **2026-09-30:** Synchronize the isolated Self feature with shared target-selection
  APIs, preserving both platform and Self contracts through immutable copies and
  incremental state checks. Target gating and Function-branch separation remain pending.

- **2026-09-30:** neoCLR experiment: add explicitly configured native implementing-type `Self`, keeping interfaces nongeneric, substituting constrained member/property/operator signatures and concrete implementations, and preserving the transport marker for native import. Reject erased Self-member calls; ordinary CLR targets remain opt-out. Extend focused coverage to generic instance cloning and record the neoCLR borrowed-receiver integration. Document the subsequent actual System.Clonable<T> migration to Clonable with a native Self result; existing Runtime Contract settings suffice. Anchor inherited Self at its conformance declaration, reject derived generic bounds without redeclaration, and validate derived Self results including explicit implementations. Keep this feature isolated from the separate compiler-boundary/multi-target refactor. Record the importer rejection boundary for obsolete generic bounds and the deferred general compiler diagnostic candidate. See `docs/lang/native-self.md` and the Runtime Contract documentation.
- **2026-09-30:** Isolate native Function/structural-type compiler work on
  `codex/neoclr-structural-types`, paired with neoCLR's `feature/function-types`.
  Main retains nominal Action transport for unit functions and ordinary Raven
  function syntax/.NET delegates. Target plumbing and unrelated contracts remain shared.

- **2026-09-30:** Document neoCLR CLI bridge behavior, semantic distinctions and
  native metadata replacement requirements. Keep native Function types deferred
  until the metadata layer and complete compiler support exist; feature-bundle
  experiments do not qualify neoCLR main or enable the feature.

- **2026-09-30:** Add experimental `CompilationOptions.NeoCLR` and
  `RavenTargetPlatform=NeoCLR` CLI profile defaults, with explicit core/unit
  consistency validation and supplied-reference-only loading. Project properties
  can override profile fields. Self, record mappings, native codegen and a complete
  capability matrix remain outside this preset; legacy CLI settings still work.

- **2026-09-30:** Load and save `RavenTargetPlatform` in Raven projects, initially
  accepting `DotNet`. Invalid platform names produce a clear project-loading error;
  the compiler driver exits cleanly. Existing reference/core selection is preserved.

- **2026-09-30:** Add immutable `CompilationOptions.TargetPlatform` selection,
  initially supporting `TargetPlatform.DotNet`. Unknown values report RAVT005
  before reference loading or output writes; platform changes block incremental
  state reuse. Reference and experimental neoCLR CLI policies remain unchanged.

- **2026-09-30:** Centralize the existing neoCLR CLI compatibility rules for
  function results, tuples and terminal Fault calls in one target component.
  Existing assembly-name triggers and ordinary .NET behavior are preserved;
  explicit target selection and capability enforcement remain future work.

- **2026-09-30:** Honor `SymbolDisplayMiscellaneousOptions.ExpandedValueTuple`
  for nominal tuple names, including nested generic arguments. Tuple declaration
  hovers request that format explicitly; ordinary source-oriented tuple display
  remains unchanged.

- **2026-09-30:** Recognize complete coverage of qualified nested union cases
  in imported generic union payloads. An empty set of missing payloads no longer
  produces a spurious RAV2100 for the enclosing case; guards still constrain coverage.

- **2026-09-30:** Infer open-generic declaration patterns from their input before
  ordinary type-name validation. Valid `value is Box box` patterns no longer
  retain a spurious RAV0305 diagnostic; unmatched inputs still require explicit
  type arguments.

- **2026-09-30:** Resolve source constraint type-parameter references against
  their declaring owner and enclosing owners. A same-named type parameter in the
  first caller no longer contaminates cached constraints or causes false RAV0320
  errors in constrained generic hierarchies.

- **2026-09-30:** Route .NET reflection loading and codegen host-type lookup
  directly through the target-owned host service. Remove the three internal
  Compilation.ResolveRuntimeType forwarding overloads while preserving setup
  ordering and per-compilation service ownership.

- **2026-09-30:** Introduce a target-owned emission contract returning backend
  results and diagnostics. Normal and macro-plugin compilation preserve those
  results alongside semantic diagnostics; .NET option validation precedes output
  writes and owns its RAVT003 diagnostic.

- **2026-09-30:** Move common nominal type inference into semantic normalization,
  removing its dependency on the .NET codegen type helper. Existing base/interface
  preference and object fallback are preserved and covered with focused tests.

- **2026-09-30:** Remove the unused public `TypeSymbolExtensions.GetClrType`
  adapter. Semantic symbols no longer offer this duplicate host/metadata conversion
  path; .NET emission uses the backend resolver with explicit usage and Unit policy.
  This is an intentional compiler API break.

- **2026-09-30:** Expose imported named-type attributes through GetAttributes and
  validate inherited attribute usage from semantic symbols instead of host CLR reflection. Source and reference-only derived attributes now inherit
  target restrictions and AllowMultiple correctly; a direct usage declaration
  replaces the base contract and retains defaults for omitted settings. Compare
  union marker metadata names directly to avoid recursive attribute-type display.

- **2026-09-30:** Unify backend type resolution around explicit usage and Unit
  policy. Honor CustomAttribute requests and preserve method-body Unit when void
  conversion is disabled; keep nested Unit as a value type. Route specialized
  attribute/method-body callers through the resolver and add regression coverage.

- **2026-09-30:** Route field emission through the per-emission runtime symbol
  resolver alongside methods and constructors. Remove the field codegen extension
  from semantic symbols, preserve tuple/metadata-proxy dispatch, and extend runtime
  coverage with named generic tuple field access across repeated emissions.

- **2026-09-30:** Move constructed generic method reflection resolution into
  .NET codegen. Semantic method symbols retain type substitutions; signature
  matching and async/closure runtime mapping use per-emission services. Extend
  repeated-emission coverage with source and imported generic method calls.

- **2026-09-30:** Move substituted constructor, method and field reflection
  resolution into .NET codegen. Remove reflection/codegen dependencies from the
  constructed-type symbol file while retaining lookup order and per-emission
  caches. Extend repeated-emission coverage with generic field reads and writes.

- **2026-09-30:** Move constructed generic reflection-type resolution and async
  parameter mapping from semantic type symbols into the .NET codegen layer.
  Preserve per-emission builder/cache ownership and add repeated-emission runtime
  coverage for imported containers of source generic types.

- **2026-09-30:** Inject .NET host services directly into metadata import and
  supply session setup with explicit references and import options. Remove unused
  host-registration forwarding APIs from shared Compilation; preserve reference
  isolation and add coverage for host paths under both import modes.

- **2026-09-30:** Move metadata-session and core-assembly state into the .NET
  target. Compilation retains snapshot compatibility checks and forwards existing
  core APIs. Bind target validation and emission to their owning compilation;
  preserve shared-session reuse with separate symbol caches and host services.

- **2026-09-30:** Give each .NET target one lazy reflection-to-symbol projector
  and inject it into metadata import. Preserve pre-setup reflection queries and
  snapshot-owned symbol caches; concurrent projector requests share one instance.
  Add cold-query, imported-member identity and shared-session snapshot coverage.

- **2026-09-30:** Move .NET host assembly loading, runtime type lookup, emit-core
  discovery and assembly/path caches into a per-compilation host service owned
  by the .NET target. Preserve process-wide cache sharing and lookup policies;
  verify local path precedence, loaded-assembly reuse and metadata-to-host type
  mapping alongside explicit-reference isolation and snapshot reuse coverage.

- **2026-09-30:** Extract .NET host reference-to-runtime path lookup from shared
  compilation into the .NET target's path resolver. Preserve NuGet, SDK-pack and
  shared-framework fallback policies, and add deterministic filesystem coverage.
  Explicit semantic reference sets and public APIs are unchanged.

- **2026-09-30:** Move resolved unit/typeof contract validation into the .NET
  runtime contract and emitted core selection into the .NET target. Shared
  compilation retains semantic lookup and diagnostic reporting. Preserve provider
  rules and core-selection behavior; extend inaccessible typeof-provider coverage
  to verify emission is rejected before output is written.

- **2026-09-30:** Validate target-core selection, unit-contract configuration and
  required typeof contract names before loading metadata during diagnostic
  collection or emission. Configuration contradictions report RAVT003 before
  missing-core errors, without writing output; symbol-shape validation remains
  after loading.

- **2026-09-30:** Report missing or unloadable metadata cores as RAVT004 from
  compilation diagnostic collection and emission. Stop before output writes,
  preserve failed-snapshot isolation, and keep syntax-only diagnostics available
  without target setup. Direct semantic queries still require a valid target;
  unrelated compiler failures are not converted into configuration diagnostics.

- **2026-09-30:** Add `CompilationOptions.DotNet` for explicitly supplied .NET
  references. Discover the reference core for binding and emission without adding
  host framework definitions. Diagnose conflicting explicit emission identities;
  preserve named-core import and legacy host-assisted constructors. Document the
  planned TargetPlatform, LangVersion, Contract and Features API.

- **2026-09-30:** Compose the existing .NET semantic-data loader, runtime contract,
  and code generator through one internal target. Move special-type names and
  tuple-family mapping into the contract while retaining shared symbol lookup,
  existing target policies, and pre-emit diagnostics. Target replacement remains
  incomplete; no new platform or public selection API is introduced.

- **2026-09-30:** Move .NET reference-path selection and metadata core discovery
  into the semantic-data loader. Compilation retains session-reuse decisions;
  explicit-only imports and host-assisted lookup retain their policies. Add .NET
  10/11 reference-core precedence tests after host fallback paths are populated.

- **2026-09-30:** Route reference import through a semantic-data loader interface.
  The .NET implementation owns PE assembly/module symbol construction, dependency
  loading, and per-compilation import caches. Preserve shared metadata-session
  lifetime while testing that imported symbols remain snapshot-owned. Target
  selection remains .NET-only; neoCLR loading/codegen is future work.

- **2026-09-30:** Compose namespace extension discovery through a lookup
  capability instead of concrete PE namespace checks, including merged source
  and imported namespaces. Test non-PE providers, deduplication, and provider
  order. Record target ownership of metadata and emission and Raven-specific
  semantic/API design in ADR-0003.

- **2026-09-30:** Route shared imported-assembly discovery through an internal
  symbol contract implemented by the existing .NET PE symbols. Preserve simple
  name/arity lookup, source precedence, and extension conversion discovery while
  keeping reflection indexes private. Public compiler APIs are unchanged.

- **2026-09-30:** Separate immutable .NET metadata reference-set construction
  from host assembly-path registration. Metadata sessions and resolvers no longer
  accept registration callbacks; compilation setup preserves the existing host
  registration order and metadata lookup precedence. Add coverage for reference
  set reuse and ordered candidates. Public target options are unchanged.

- **2026-09-30:** Move .NET metadata-context ownership and path/identity loading
  into an internal metadata session shared by compatible compilation snapshots.
  Preserve reference policy, per-snapshot symbol/cache ownership, and existing
  context lifetime. Strengthen coverage of metadata queries after prior-snapshot
  collection and reference replacement without mutating earlier symbol results.

- **2026-09-30:** Extract .NET metadata-context construction, reference resolution,
  and assembly identity reading into an internal .NET component as the first
  target-boundary prototype. Preserve public APIs, reference fallback policy,
  incremental context lifetime, and runtime contracts. Add coverage for import
  mode and reference-set transitions between compilation snapshots.

- **2026-09-30:** Document the independent neoCLR main backport of callback function
  syntax and OfType, preserving its existing nominal delegate metadata, runtime
  representation and introspection contracts. This target-library backport does
  not change general Raven CLI emission or Runtime Contract configuration.

- **2026-09-29:** Record isolated neoCLR instance Function target preservation and
  absent adapter declaration metadata, plus structural-family reference browsing
  through RavenDoc's existing authored-page navigation. No general CLI emission
  or publisher change is introduced.

- **2026-09-28:** Document the isolated neoCLR Function migration and nominal type
  descriptor split. Document transitional Function: MethodInfo target inspection,
  qualified target ToString, Function-specific Object inheritance and value/reference
  equality, with target reference/import changes and the shared interface deferred.
  Runtime typeof configuration stays unchanged; updated references
  expose NominalTypeInfo and TypeInfo.IsNominalType/DisplayName. The follow-up adds
  FunctionTypeInfo.Parameters/ReturnType/InvokeMethod, IsFunctionType, GetMethods
  discovery of synthesized Invoke, optional declaration metadata and lazy OfType
  filtering. Record target consumer
  evidence, structural member/documentation direction and a deferred source-order
  getter-emission candidate. Callable import now uses structural Function shapes. On the isolated neoCLR target, unit-returning
  function syntax now selects inhabited Func transport so it agrees with generic
  unit-result functions. Other targets retain Action selection; 65 focused tests
  pass. No new syntax or Runtime Contract setting is introduced. Record completed
  native delegate removal, structural comparer adapters and bounded Object/member
  introspection limitations in the integration guide.

- **2026-09-30:** Validate generic argument constraints in storage annotations,
  including nested generic arguments, array elements, nullable/byref element
  types, and containing types. Invalid annotations report the existing constraint
  diagnostic instead of reaching emission. This is an independent compiler fix;
  experimental union/intersection syntax and runtime policies are not included.

- **2026-09-28:** Bind function type arguments in generic construction and
  invocation expressions. Constructors such as `List<() -> ()>()` now initialize
  their values instead of silently emitting no operation. Invalid signature
  types report diagnostics; ordinary .NET constructor and runtime tests cover
  this independently of target-specific transport policies. Record the standalone
  main-based fix, its independent main integration and isolated neoCLR integration
  in the compiler integration guide.

- **2026-09-28:** Keep newline-separated match arms distinct when an identifier
  result is followed by a union-case pattern. Nominal lambda lookahead respects
  newlines in trailing token trivia.

- **2026-09-28:** Support explicit property parameter deconstruction such as
  `{ x: let horizontal, y: let vertical }: Point` in named functions and
  parenthesized lambdas. Read listed members once, preserve nested coverage
  diagnostics, and render source/imported property patterns on one signature
  line. This slice does not introduce `{ x, y }` shorthand.

- **2026-09-28:** Support nominal parameter deconstruction on named functions and
  lambdas, including `rows.Select(Row(let value) => value)`. Reuse `Deconstruct`
  binding and extraction, preserve imported pattern display, and reject nullable,
  narrowing, and refutable nested inputs. Unsupported extraction forms receive
  a context diagnostic instead of reaching emission.

- **2026-09-28:** Preserve parameter patterns in `PatternParameterAttribute` and
  expose source/imported binding structure through `IParameterSymbol.BindingPattern`.
  Show patterns in shared symbol display and editor signature help, retain them
  through generic substitution, and suppress generated argument-name inlays.
  Unknown or malformed metadata falls back to ordinary parameter presentation.

- **2026-09-28:** Support irrefutable tuple/sequence parameters on named functions
  and methods with bodies. Bind extracted names as locals while retaining one
  generated incoming parameter. Cover block/expression bodies, captured bindings,
  and cold declaration queries; reject duplicate bindings and unsupported
  by-reference/bodyless contexts. Validated on modern .NET only.

- **2026-09-28:** Reject refutable function-expression parameter patterns with
  `RAV1618`, including nested patterns. Preserve fixed-length array destructuring,
  rest-only sequence binding, and total tuple/record deconstruction. Existing
  length-constrained parameter patterns on arrays of unknown length must move
  conditional extraction into the body. The incoming ABI parameter list is unchanged.

- **2026-09-28 (neoCLR experiment):** Target core NeoCLR.CoreProbe selects
  System.Tuple for tuple syntax and special-type resolution; ordinary .NET targets
  retain System.ValueTuple. The initial reference/runtime family supports one through
  seven components; unit remains System.Void. Restore the existing main-branch
  void-pointer projection from adaaa3db2 while retaining target nominal Void generics.
  Requires matching neoCLR reference/importer/library artifacts; not a main-branch
  naming policy or a full ValueTuple API implementation.

- **2026-09-28:** Preserve underlying generic tuple identities during target metadata
  emission, including nested tuple fields and constructor references. Emit tuple
  construction through its ordinary value-type constructor; avoid constructing a
  generic factory from a metadata proxy. Ordinary .NET ValueTuple tests cover this
  independently of target-specific naming policies.

- **2026-09-27:** Report an error when string interpolation cannot find a usable String.Concat
  overload in the selected reference library, instead of silently dropping the
  expression. Existing successful .NET interpolation behavior is unchanged.

- **2026-09-27:** Exclude conventional target/artifacts build outputs from automatic
  language-server solution/project discovery and watched-file reloads, including
  nested restore assets. Preserve source project restore notifications and explicit
  references. Generated solutions no longer displace the source workspace group.

- **2026-09-27:** Sort language-server completions alphabetically by display name
  across item kinds, including namespaces, instead of ranking each kind separately.

- **2026-09-27:** Keep generic extension-container parameters out of nested
  closure runtime identities. Extension parameters belong to emitted methods;
  closures already carry the corresponding aliases. Fix the SDK bootstrap's
  Raven.Core WithContext failure while retaining generic async owner support.

- **2026-09-27:** Preserve enclosing generic arguments in async state-machine
  locals and generic await-registration signatures, including nongeneric methods
  on generic classes and nested generic owners. Redirect implicit field writes
  after await through the original receiver. Focused ordinary .NET execution
  covers captures, explicit/implicit field receivers and nested generic types.
  No Runtime Contract options or source syntax change.

- **2026-09-27:** Omit receiver-bound generic parameters from compact extension
  member labels on receiver pages, retaining parameters chosen by the caller.
  Substitute receiver arguments throughout partially inferred method labels.
  Extension-container declarations retain their generic parameter lists.

- **2026-09-27:** Select only the current API navigation entry, rather than every
  namespace function sharing its directory. Keep the containing type highlighted
  on member pages without a dedicated navigation entry.

- **2026-09-27:** Resolve applicable extensions for open generic API types using
  their type parameters. Keep extension-container declarations visible regardless
  of the reader filter, exclude ordinary operators from extension listings, and
  omit inherited instance members from static classes.

- **2026-09-27:** Lay out inherited/extension member toggles side by side when
  space permits, wrapping naturally on narrow screens beneath the grouping control.
  Encode grouping and both filters in shareable URLs; valid URL choices override
  saved preferences, preserving other parameters and fragments.

- **2026-09-27:** Admit constructed source generic types inside imported target
  metadata signatures, including `TaskCompletionSource<Holder<string>>` locals.
  Recognize emitted generic definitions as well as their arguments before using a
  persisted signature; normal CLR emission remains unchanged. Focused ordinary
  .NET execution validates both default and target-metadata modes.

- **2026-09-27:** Correct generic parameter ownership for shared captures in async
  methods: display-class fields and state-machine closure references now use their
  owning type's parameters. Scalar and array captures execute with value and reference
  substitutions on ordinary .NET. Generic containing-type async state-machine arity
  remains a separately reproduced limitation; no Runtime Contract option changes.

- **2026-09-27:** Escape XML documentation prose when converting it into
  RavenDoc Markdown, keeping generic names and literal ampersands visible instead
  of treating them as HTML. Markdown-authored content keeps its existing behavior.

- **2026-09-27:** Add a persisted Show extension members reader toggle when a
  type has applicable extensions. Filter extensions independently of inherited
  members in both grouping modes, updating counts and the page outline.

- **2026-09-27:** Add linked derived-type, derived-interface and implementing-type
  sections to RavenDoc pages, including marked indirect relationships. Index only
  documented types, respecting selections and exclusions; match generic contracts
  by their original definitions for source and imported metadata. Label interface
  base contracts as inherited rather than implemented.

- **2026-09-27:** On the neoCLR target, discard imported generic results whose
  type is the configured unit representation exactly once. Direct completion-only
  awaits no longer leave an inhabited System.Void on the evaluation stack.
  Preserve CLI no-result returns and existing Runtime Contract configuration;
  this target integration remains on the experimental branch.

- **2026-09-27:** Infer unannotated synchronous block-lambda results independently
  of an initial completion-only delegate hint when other overloads can return a
  value. Preserve parameter inference. Task.Run value callbacks work with explicit
  or inferred type arguments; a unique Action target still rejects explicit value
  returns. Runtime Contract options are unchanged.

- **2026-09-27:** Resolve simple imported type receivers independently of metadata
  order: select the nongeneric member of a same-scope type family for calls such
  as Task.Run, preserving explicit generic annotations, aliases and local/parameter
  shadowing. No Runtime Contract setting or emitted metadata contract changes.

- **2026-09-27:** Share captured locals between state-machine async methods and
  their callbacks across suspension and completion. The state machine retains one
  closure per invocation instead of copying values into separate callback storage.
  Runtime Contract configuration is unchanged. Generic-method closure metadata
  remains a separately tracked pre-existing limitation.

- **2026-09-27:** Use a compact documentation type scale: 15px equivalent prose
  and member labels, 13px code blocks/signatures, and restrained headings. Sizes
  use relative units and overridable CSS variables; syntax highlighting and browser
  text scaling remain intact. Wrap long inline code within prose on narrow screens
  while preserving horizontal scrolling inside code blocks.

- **2026-09-27:** Preserve containing assembly and module identity on synthesized
  extension-property symbols. Semantic API consumers can identify projected
  properties by their declaring assembly for source and imported CLI metadata.
  Correct imported method override flags using CLI slot reuse, excluding
  constructors and new-slot interface implementations. Runtime Contract
  configuration and emitted behavior are unchanged.

- **2026-09-27:** Expand RavenDoc semantic API pages with separate union case pages,
  companion-member merging, nominal generic/delegate names, namespace-function
  navigation, independently scrolling sidebars and direct union/enum navigation
  links. Measure available sidebar height below notices and wrapped headers so
  the final navigation entries are reachable before scrolling the article. Wrap
  long declaring-type headings, counts and page-outline links to prevent
  horizontal page overflow.
  Show inherited members, interface contracts, closed hierarchies and
  opt-in semantic extension lookup. Link inline interface origins and distinguish
  required/default interface bodies from declared, inherited and overridden
  implementations. Add reader controls for member-kind/declaring-type grouping
  and inherited-member visibility, keeping static members on their declaring
  type. Show extensions in the corresponding member
  groups with an E icon badge and linked origins. Merge separately authored Markdown by exact
  documentation ID, rejecting duplicate or unmatched content. Demonstrate authored
  type/member additions in the sample site. No Runtime Contract changes.

- **2026-09-27:** RavenDoc omits namespaces without documented members of their
  own from API navigation by default, promoting populated descendants without
  changing page URLs. Enable `showEmptyNamespaces` or `--show-empty-namespaces`
  to retain namespace grouping rows in hierarchical or flat navigation.

- **2026-09-27:** Preserve authored attributes on union case type symbols and emit
  them on the corresponding generated nested case types, including generic union
  companions. Validate case attributes against the case type's AttributeUsage;
  invalid targets are diagnosed instead of silently omitted. Case attributes are
  not copied to constructors. Runtime Contract configuration is unchanged.

- **2026-09-27:** Preserve array element types in the target metadata context when
  emitting constructed generic signatures. Reference-only contracts such as
  Box<int[]>, Box<string[]> and jagged arrays no longer mix compiler-host and target
  reflection types. Nullable element annotations remain metadata annotations.
  Runtime Contract settings and source semantics are unchanged.

- **2026-09-27:** Document the target-only System.Runtime.GC facade, exact scalar/control
  service bridge, object-count limits and focused neoCLR validation. No compiler or
  Runtime Contract configuration change.

- **2026-09-27:** On the heap-async target with an explicit target core, recognize
  target Task entry results and retain the selected Main's metadata signature for
  target-owned startup adaptation. This includes unit/int/Result task payloads;
  ordinary CLR targets keep their existing entry bridges. The resulting target
  images require neoCLR import and are not CLR executables.

- **2026-09-27:** Document neoCLR import of explicit application interface methods,
  nominal receivers, private metadata and remaining admission limits. Compiler
  behavior and Runtime Contract configuration are unchanged.

- **2026-09-27:** Document target-only neoCLR constructor/member reflection contracts,
  params activation, source field admission and static ownership preservation. No
  Raven compiler behavior or Runtime Contract setting changes.

- **2026-09-27:** Document neoCLR development admission for nominal interface defaults
  and public/private static helpers, focused consumer evidence and the deferred
  private-instance-helper metadata candidate. Target documentation only; no compiler
  behavior or Runtime Contract configuration changes.

- **2026-09-27:** Document development Number static contracts and concrete parsing
  in the neoCLR reference surface, the independently integrated general compiler
  prerequisites and bounded target numeric specialization. No Runtime Contract
  configuration change; broad static/default/interface accessibility remains
  separate from this first consumer's admission limits.

- **2026-09-27:** Document neoCLR's Unicode casing and Int64 parsing/formatting
  reference additions, standard error union, bounds properties and archived-profile
  boundary. Target integration only; no compiler behavior or Runtime Contract
  configuration changes. Record focused consumer and exact signature validation.

- **2026-09-27:** Document neoCLR's development Encoding/Decoder/Encoder reference
  surface, selected stream constructors, standard state/error unions and explicit
  StreamWriter.Finish. Custom encodings need CreateEncoder. Target integration only:
  no compiler behavior or Runtime Contract configuration changes. Focused neoCLR
  consumers verify built-in/custom codecs, progress, ownership, finalization and
  the maximum writer bound.

- **2026-09-27:** Make bodyless authored interface static functions and getters
  abstract in source semantics, admit interface operator requirements, and resolve
  constrained operators through static abstract constraints. Emit general constrained
  static calls and property reads instead of special-casing `IParsable.Parse`.
  Include inherited instance and static abstract interface members in constrained
  type-parameter lookup, so a derived numeric contract retains base capabilities.
  Classify generic constraint kinds from symbols during emission, avoiding unsupported
  reflection queries on constructed target-metadata signature types.
  Executable tests cover custom methods, getters and unary/binary operators plus
  rejected mismatched implementations. Runtime Contract configuration is unchanged;
  target runtimes still need static abstract dispatch support.

- **2026-09-27:** Emit nongeneric companion cases from generic union consumers
  without attempting to construct a generic metadata type. Matching an imported
  empty case works in ordinary and target-metadata emission; no Runtime Contract
  option or union metadata convention changes.

- **2026-09-27:** Fix neoCLR terminal-fault flow analysis losing diagnostics from
  ordinary calls. Read contextually bound trailing expressions from their statement
  instead of recursively binding during flow analysis. Missing names and invalid
  invocations reject compilation again; cold Fault control-flow queries remain
  terminal. No Runtime Contract configuration or emitted metadata changes.

## 0.1.13 - 2026-09-27

### Breaking changes

- Standalone postfix propagation now surrounds the complete `await` or `try`
  expression: `await operation?` means `(await operation)?`, and `try operation?`
  means `(try operation)?`. Use `await (operation?)` or `try (operation?)` when
  propagation must occur inside the operand.

### Changes

- **2026-10-25:** Fix RavenDoc classifying static `Invoke` methods as `self(...)` invocation operators. Only instance `Invoke`/`self` methods follow this convention, for both source and imported metadata.

- **2026-09-27:** Include namespaces in expression completion and retain separate
  generic arities for type and function suggestions, with type parameters in
  their labels. Resolve imported member-union pattern heads to their constructed
  variant types for semantic queries and hover.

- **2026-09-26:** Preserve generic method-group arguments supplied by an enclosing
  method when converting to delegates or passing higher-order arguments. Such
  arguments are fixed context, not unresolved inference slots. Fix rejected typed
  delegates and direct higher-order calls that previously emitted default returns
  without diagnostics. Uninferred methods remain invalid. No Runtime Contract
  setting or metadata convention changes.

- **2026-09-26:** Distinguish member overloads by generic arity when checking
  duplicate declarations, reusing/filtering signature skeletons and looking up
  members. Ordinary and generic methods with identical value parameters can coexist in either declaration order;
  same-arity duplicates still report RAV0111. Explicit type arguments no longer
  select a nongeneric overload when another candidate accepts partial type arguments.
  No Runtime Contract setting changed.

- **2026-09-25:** Document neoCLR's EquatableTo/ComparableTo interface renames and
  explicit ConvertibleInto contract, target record configuration, artifact migration
  and focused validation. Record the pre-existing generated-record assignment
  limitation; no compiler code or default .NET interface behavior changes.

- **2026-09-25:** Document neoCLR JsonValue slice configuration for the existing
  RuntimeTypeOfContract and its instance-library closure limitation. No compiler
  code, metadata convention or neoCLR-specific main-branch policy is changed.

- **2026-09-25:** Document neoCLR's public reflection extensions, original source
  access admission, application property projection and terminal Fault import.
  Record focused consumer/GC validation and remaining bridge limitations; no new
  compiler Runtime Contract setting or neoCLR policy integration into main.

- **2026-09-25:** Document checked deferred neoCLR storage for hoisted Result fields
  in reference async states; bridge/runtime change only, no compiler or Runtime
  Contract setting change. Record pending-await/GC validation and remaining limits.

- **2026-09-25:** Document neoCLR Console object fallback and unboxed scalar
  overload integration; no Raven compiler or Runtime Contract configuration change.

- **2026-09-25:** Document neoCLR bridge Main(string[]) argument injection, excluding
  the executable through a managed startup adapter; no Raven compiler or Runtime
  Contract change. Focused argument/GC and signature checks pass.

- **2026-09-25:** Treat neoCLR `System.Fault(string)` as a terminal call for
  unreachable-code, return-path and out-parameter analysis; recognize terminal
  statements during lowering/emission while retaining the runtime invocation.

- **2026-09-25:** Document the neoCLR public JSON DOM closed hierarchy, kind-specific
  APIs and standard JsonError union projection; no compiler or Runtime Contract change.
  Document neoCLR MemoryStream/JSON DOM I/O integration and frozen-parser
  range-expression limitation; no compiler or Runtime Contract change. Document neoCLR HTTP context/configured-response lifecycle integration,
  Disposable mapping and deferred frozen-toolchain capture/discarded-unit propagation issues.
  No compiler semantics change. Document neoCLR HEAD and bounded HTTP response-framing integration,
  private bridge conversion/import limits and focused peer validation; no compiler
  or Runtime Contract changes. Document neoCLR Put/Patch/Delete overload and factory integration
  through existing Task/Result contracts; no compiler policy change. Document neoCLR WithHeader construction and wire validation through
  existing Result/reference mappings; no compiler policy change. Document neoCLR header lookup generic signatures and internal helper
  admission, with no compiler policy change. Document buffered neoCLR POST signature/internal-helper admission and
  async propagation sample validation; no compiler or Runtime Contract changes. Document neoCLR HttpStatusCode enum and enum-payload integration,
  typed response signatures and optional property-pattern syntax; no compiler policy
  changes. Record neoCLR final-status API projection and executed propagated
  extension/Object error conversions, with deferred fixture emission observations;
  no compiler semantics or Runtime Contract changes. Document neoCLR's remaining empty-case error union migrations,
  EntryKind enum conversion, resolved isinst case-type flags, inactive defaults and
  concrete generic/payload projection limits. No compiler emission policy or Runtime
  Contract setting changes. Record System.Enum TypeInfo/generic helper target integration, typed snapshots,
  enum formatting and the bounded metadata/collection admission changes. Record
  nongeneric sequential payload-union library projection, preserved private-call
  access during argument conversion, GC/rejection checks and remaining generic
  and overlapping-layout limits. Follow with public HttpError target integration,
  source-projected case consumer binding and constructor instruction preservation.
  Record async-local/interpolation observations as unresolved compiler candidates;
  no Raven compiler policy or Runtime Contract setting changes. Record the closed
  address hierarchy probe and its target bridge allowance for protected direct-base
  constructor calls; private and unrelated calls remain outside that allowance.
  Follow with public address-family projection, typed DNS/Socket integration and
  the Result<byte[], string> target observation; no compiler fix or configuration
  change is claimed. Record cancellation source/token/registration
  integration, exact source-reference token layout, captured receiver admission,
  private-helper guards and GC evidence. Record the nested callback/outer-array
  emission observation for independent reduction; compiler policy remains unchanged.
  Record HttpClient optional-string BaseUri and string/Uri Get signature integration,
  handler/GC/interoperability evidence and unchanged compiler/Runtime Contract policy.
  Record bootstrap-only DNS/socket cancellation hooks, native ownership checks and
  subsequent managed DNS/socket token overloads and exact access/signature checks.
  Record deferred generic-helper, async and nested-capture fixture observations for
  independent reduction; compiler policy remains unchanged.
  Record subsequent token-aware HTTP handler signatures and GetString integration,
  migrated async handlers, cancellation/GC/interoperability evidence and unchanged
  Runtime Contract configuration. Custom handlers must rebuild with the token parameter.


- **2026-09-24:** Record neoCLR System.Web.Http target integration, handler importer access
  correction and remaining async result/assignment/hoisted-local compiler observations. Runtime Contract and
  compiler emission are unchanged; no general compiler fix claimed. Extend the
  companion notes for HttpServer and received request headers, matching artifacts
  and independent client/GC validation. Document the shared HTTP deadline bridge,
  bootstrap-only cross-slice access, private service ABI and application visibility
  checks; compiler emission and public API signatures remain unchanged. Document the
  managed Uri/UriError reference catalogs, Object/interface/collection conversions
  and URI comparison probe; this addition requires matching neoCLR artifacts but no
  Raven compiler or Runtime Contract changes. Record the standard-syntax HTTP-error
  union investigation and follow-up bridge support for constructor initialization and
  conditional case outputs. The reduced nested-union application executes with GC
  checks, including empty-case-only explicit layouts and a separately compiled
  dependency. Nonempty explicit layouts remain rejected; legacy erased-carrier
  nesting and public runtime-library migration remain open. Document the bounded
  empty-case bootstrap path, matched reference contracts, checked constructor lowering
  and helper-name encoding, with execution and five reference rejection checks. No Raven
  compiler fix or Runtime Contract change is claimed. Record bootstrap case-metadata
  preservation, separate reference-consumer compilation and generic companion metadata
  checks. Raven conventions stay at the development bridge boundary; no neoCLR runtime
  dependency or platform case-map standard is introduced. Document shared core-owned
  IUnion import and ordinary interface dispatch, retaining the source-owned bootstrap
  path; production packaging remains pending. Record the reusable in-place empty-case
  union reference projector and SocketError consumer/reprojection/native-import checks;
  subsequently migrate public SocketError through embedded-source reference generation,
  conditional case binding and ordinary IUnion support. Remove its Is*/Get* helpers;
  matching artifacts must be rebuilt. Nested source-union/GC, TCP/listener and selected
  HTTP checks pass. Extend embedded-source projection to DnsError and UriError,
  reusing the supplied core protocol sequentially; document the remaining
  payload-bearing explicit-layout boundary. No compiler policy or Runtime Contract
  option changes.
- **2026-09-25:** Preserve the target metadata identity of annotated reference-type
  generic arguments during emission, including extension signatures such as
  `List<object?>`. This avoids mixing compiler-host and target reflection types.
  Nullable value-type projection and public Runtime Contract settings are unchanged.

- **2026-09-24:** Generate member parameter and property/return/field/event value
  sections from symbols, including undocumented members, with links to local types
  and generic arguments. Merge authored descriptions into that structure and label
  the owning type as Declaring type. Keep each overload contract within its section.
- **2026-09-24:** Document neoCLR Socket.Connect address-sequence overload and private
  fallback service, matching target artifacts and unchanged Runtime Contract,
  compiler semantics and generated state machines. No general compiler fix claimed.
- **2026-09-24:** Document neoCLR Socket Listen/Accept/GetLocalPort integration,
  expanded socket error cases and a verified two-process echo. Compiler semantics
  and Runtime Contract settings remain unchanged; matching target artifacts required.
- **2026-09-24:** Document neoCLR Dns Task/Result/Sequence integration and verified
  localhost TCP echo, with matching target artifacts and unchanged Runtime Contract.
  Record generic-array MetadataLoadContext and nested callback capture failures as
  deferred independent-reproduction candidates; no general compiler fix is claimed.
- **2026-09-24:** Document the neoCLR target TCP client Task/Result integration,
  private completion types and matching artifact requirements. Compiler semantics,
  state-machine emission and Runtime Contract configuration are unchanged. Record
  direct error-case testing and hoisted non-defaultable Result limitations exposed
  by the locally verified socket demo, including collection during pending connect
  and receive; no general compiler fix is claimed. Extend target integration
  evidence to Socket.Send snapshots and a bidirectional echo (30 collections,
  zero retained objects), private transfer-service renaming, and use of the
  existing unparenthesized await propagation fix with a matching compiler.
- **2026-09-24:** Document neoCLR String.Intern target metadata and exact importer
  binding to execution-owned runtime pools. Literal emission and Runtime Contract
  configuration remain unchanged; rebuild matching target metadata and runtime.
  Align String parameter names with their roles; named callers must replace
  value0/value1, while positional signatures remain compatible.
- **2026-09-24:** Document neoCLR target String sequence construction and explicit
  Collection.Count integration, with unchanged compiler/Runtime Contract settings.
  Record the direct empty-collection emission limitation and typed-array workaround;
  Iterable construction remains a future option, not an implemented overload.
- **2026-09-23:** Match an explicitly configured unit value with its selected
  imported type during symbol equality and hashing, including generic interface
  return types. Preserve source unit semantics and no-result return emission;
  unconfigured unit and unrelated/source-shadowing types remain distinct. Validate
  ordinary .NET interfaces with an opt-in System.ValueTuple unit representation.


- **2026-09-24:** Add optional `googleAnalyticsId` site configuration to include
  the Google tag on authored and generated API pages. Analytics remains disabled
  by default; reject invalid GA4 measurement IDs.

- **2026-09-24:** Render namespaces consistently as expandable API Browser groups,
  including those with only an overview in flat mode. Use declared built-in type
  names such as Object, String and Char in navigation and page headings; retain
  Raven aliases in declaration and member signatures.

- **2026-09-24:** Add RavenDoc `namespaceNavigation: flat` and CLI
  `--namespace-navigation flat` for alphabetically ordered peer namespaces in the
  API Browser. Keep hierarchical navigation as the default, preserve type/case
  grouping and page URLs, and demonstrate the option in the sample site.

- **2026-09-24:** Add persistent System/Light/Dark controls to RavenDoc, apply the
  selected theme before rendering, follow live system changes and share the Raven
  website's dark syntax palette. Fix active sidebar and filter colors in dark mode.
  Expand the sample doc site to demonstrate shared navigation, page metadata,
  highlighted snippets, favicon and themes alongside generated APIs.

- **2026-09-24:** Allow a site-configured favicon on authored and generated API
  pages, resolving the icon relative to the site root. Correct the class mapping
  in section navigation so sidebar classes also use the C icon.

- **2026-09-24:** Share the Raven website's Highlight.js grammar and syntax colors
  with RavenDoc, replacing its separate reduced lexer. Publish the pinned engine
  and license as local assets for highlighted examples and API declarations
  without a CDN dependency. Preserve union constructor xrefs on grouped case pages.

- **2026-09-24:** Recognize explicitly attributed CLI custom unions with nested
  cases, case constructors and paired `IsCase`/`GetCase` accessors, even without
  a boxed `Value` property. Import them as `IUnionSymbol` so RavenDoc renders union
  signatures, U icons and grouped cases. Unmarked and malformed carriers remain
  ordinary types. This adds metadata recognition, not a new extraction ABI.
  Keep same-named namespace types visible beside union cases, retain case
  constructor links, and identify classes with C icons in RavenDoc. Union carrier
  constructor xrefs also resolve to the union page where their cases are rendered.

- **2026-09-24:** Extend RavenDoc with separate nested main menus, section side
  navigation compiled from local `toc.yml` files, and independent page outlines.
  Share authored and generated API navigation through one model and responsive
  API Browser, with expandable groups, filtering, current-location highlighting,
  and a mobile off-canvas drawer. Add Markdown/HTML front matter for title, landing
  layout and outline visibility, configurable availability notices, API selection
  and route-map export. API lists now default to name-first compact signatures;
  full declarations remain opt-in in lists and always appear on detail pages.
  Distinguish interfaces, enums, unions, delegates, structs and static members through icons. Existing root TOCs,
  branding and source-link relocation remain supported.

- **2026-09-24:** RavenDoc can build complete documentation sites from a JSON
  configuration with custom Markdown pages, DocFX-style `toc.yml` menus, a generated
  API-reference section, project branding and copied assets. Authored links follow
  relocated pages and API xrefs; navigation preserves Raven union case grouping.
  Namespace navigation and local symbol links exclude dependency-owned and empty
  compiler-only namespaces rather than pointing to pages that are not published.

- **2026-09-24:** Parse standalone postfix propagation around complete `await`
  and `try` expressions: `await Foo()?` means `(await Foo())?`, and `try Foo()?`
  means `(try Foo())?`. Explicit operand parentheses retain inner propagation;
  conditional access and one-carrier-per-`?` behavior are unchanged.

- **2026-09-24:** Add AllowNullableValueTypes (default true), the
  RavenAllowNullableValueTypes project property and --no-nullable-value-types /
  --nullable-value-types compiler switches. Opting out rejects nullable value type
  declarations with RAV0407 while retaining nullable reference annotations.
  Preserve the option through project loading/saving and editor invalidation.

- **2026-09-24:** Preserve the inherited Object.Equals parameter's nullable reference
  annotation when synthesizing record equality. Body selection recognizes the
  annotated Object type; emitted metadata and imported symbols retain its contract.
  Generated typed record-class Equals now accepts a nullable record reference;
  record-struct parameters remain values and explicit Equals declarations are kept.
  Match top-level nullable reference annotations when emitting interface methods,
  preserving dispatch without erasing nullable value wrappers. No new Runtime
  Contract option or nullable-value behavior changes. Generated class comparison
  operators also accept nullable record references, preserving explicit operators;
  internal equality null guards use reference identity to avoid operator recursion.

- **2026-09-23:** Match an explicitly configured unit value with its selected
  imported type during symbol equality and hashing, including generic interface
  return types. Preserve source unit semantics and no-result return emission;
  unconfigured unit and unrelated/source-shadowing types remain distinct. Validate
  ordinary .NET interfaces with an opt-in System.ValueTuple unit representation.

- **2026-09-23:** Compare and hash array symbols by element type, rank and fixed
  length rather than their construction namespace/container. Imported CLI array
  parameters now match source-declared interface implementations and emit working
  interface dispatch. Runtime Contract configuration is unchanged; regression
  coverage uses ordinary .NET metadata, without neoCLR-specific declarations.

- **2026-09-23:** Initialize propagation temporaries at their declaration when no
  exception-conversion boundary is needed. Avoid hoisting an uninitialized carrier
  for `(await operation)?`; preserve protected exception conversion and precedence.

- **2026-09-23:** Add explicit provisional async cancellation propagation on neoclr:
  RavenPropagateAsyncCancellation / WithAsyncCancellationPropagation selects
  IsCancelled and SetCancelled, cancelling on immediate/resumed await without
  consuming a payload. Preserve .NET defaults and ordinary Result propagation.
  Diagnose missing members and await in for loops pending suspension-aware iterator
  cleanup. Project evaluation and incremental options retain the selection.

- **2026-09-21:** Expose the provisional heap-state and exception-capture policies
  through RavenHeapAsyncStateMachines and RavenCaptureAsyncExceptions project
  properties on neoclr. CLI and editor project evaluation now share the selected
  policy; omitted properties preserve the .NET defaults.

- **2026-09-21:** Complete the provisional neoCLR builder integration: resolve
  System.Tasks.Task<T> and target builder metadata, admit by-value reference
  protocols and initialize captured parameters in heap-state constructors.
  Awaitless heap async methods also use the builder. Default .NET behavior stays
  covered by 38 focused checks; neoCLR executes ten async source scenarios.

- **2026-09-19:** Add an opt-in, provisional heap async state-machine policy on the
  neoCLR integration branch. Reference states are constructed and retained across
  pending awaits; default .NET state machines remain value types. Validate both
  policies with two awaits and forced GC on .NET. This does not yet establish
  generated async execution on neoCLR.

- **2026-09-19:** Preserve struct-field storage when invoking through a class local,
  parameter or nested reference owner. Field-address emission now loads reference
  owners instead of addressing their reference slots. This is a general CLI
  emission correction; Runtime Contracts and source semantics are unchanged.

- **2026-09-19:** Preserve generic unit payloads in async `Task<unit>` and
  `ValueTask<unit>` returns. Explicit `return ()`, pending completion and awaitless
  completion now use the generic result path; expression-bodied async methods
  receive async lowering. Nongeneric Task return diagnostics remain unchanged.
  This is a general .NET compiler fix with no target-specific policy changes.

- **2026-09-19:** Add provisional compiler API WithAsyncExceptionCapture(false) on
  the neoCLR branch. It omits the generated async catch wrapper and SetException
  lookup without inspecting task payloads; ordinary .NET capture remains the default.
  Preserve the policy across option copies and invalidate incompatible incremental
  state. Exercise immediate/pending propagation, early-return side effects and
  unrelated payloads. Source handlers/disposal, target builders and end-to-end
  neoCLR async remain separate work; no CLI/project setting or stable ABI is added.
  Validate 61 focused checks and the 119-test functions/async selection on .NET 11.

- **2026-09-19:** Add the neoCLR-only `RavenGraphemeChar` contract: single-cluster
  literals bind as Char and emit the target's validated FromString factory;
  patterns and typed array/byref operations preserve text-valued characters.
  Numeric Char conversions/arithmetic are rejected. .NET's default Char contract
  and the previous experimental scalar option remain available and unchanged.
  Host StringInfo supplies literal diagnostics; the runtime revalidates against
  its pinned Unicode rules. End-to-end neoCLR execution covers grapheme matching,
  arrays and iteration, alongside focused compiler diagnostics tests.

- **2026-09-19:** Emit declaration-level expression-bodied indexer getters on classes
  and structs, instead of throwing during emission. Target Runtime Contracts are
  unchanged. Ordinary .NET execution and indexer diagnostics/completion tests pass.

- **2026-09-19:** Add the experimental `RavenUnicodeScalarChar` project contract on
  the neoCLR branch: supplementary literals and patterns, scalar diagnostics,
  32-bit Char array/indirect operations and runtime-validated numeric storage.
  Default .NET Char behavior remains unchanged. Rebuild the matching target
  compiler/reference/runtime together. Focused compiler and neoCLR execution
  checks cover this policy; wide numeric casts retain ordinary narrowing.

- **2026-09-19:** Document the target-only neoCLR Utf8 Sequence/Result API and
  String.IsEmpty property migration. Compiler semantics and unit/System.Void
  Runtime Contract settings are unchanged; rebuild target metadata and runtime.

- **2026-09-19:** Document the neoCLR ExecutingAssembly, Sequence-based assembly/module
  discovery and module-scoped Info tokens. Runtime Contract configuration and compiler
  semantics/emission are unchanged; target consumers rebuild. Runnable sample and
  interface-completion checks pass. Dynamic loading remains future RuntimeContext work.
  Record a loop/local-name diagnostic as an unvalidated general follow-up. Extend
  Sequence<T> to every remaining Introspection collection result: use Count and
  rebuild callers; indexing, iteration and query extensions remain supported.
  Native arrays remain private, with no additional compiler change. Document
  TypeInfo as the fourth sealed MemberInfo case, optional DeclaringType, same-file
  family authoring and preserved nested source ownership. Consumers rebuild and
  update exhaustive matches and owner access; Runtime Contract settings are unchanged.
  Record the target importer fix that reserves a zero parameter-token slot for
  receivers in free-function lowering, restoring value-type constructor admission.

- **2026-09-19:** Document neoCLR source assembly/module/token retention and logical
  System.Runtime reference mapping. No compiler or Runtime Contract change; public
  discovery/token APIs remain target work. Eighteen metadata/scope checks pass.

- **2026-09-19:** Document neoCLR's direct TypeInfo acquisition through the existing
  configured typeof resolver and Object.GetType. No compiler semantic/emission
  change; target callers rebuild and the internal CLI-only Type shell is hidden.
  Admission, saved-program execution and language-server acquisition checks pass.

- **2026-09-19:** Document neoCLR's sealed Info interfaces, preserved permitted-type
  reference metadata and executable public-interface matches. No Raven compiler or
  Runtime Contract change. Record inaccessible-leaf diagnostic wording as a deferred
  general improvement; 73 slices regenerate and 12 descriptor admission checks pass.

- **2026-09-19:** Document the neoCLR importer correction preserving nested
  Option/Result case ownership from emitted CLI metadata. No Raven compiler or
  Runtime Contract change; 73 source slices regenerate and 12 admission cases pass.

- **2026-09-19:** Finish the neoCLR branch audit: keep the shared explicit-reference
  policy in the project service, remove its redundant evaluator guard, and retain
  unit-contract project coverage alongside array-policy tests. All 47 main and 52
  neoclr project-system checks pass. Rename the integration branch to neoclr and
  remove the eight integrated temporary fix branches; target policies stay separate.

- **2026-09-19:** Document neoCLR typed error source authoring: checked erased case
  storage and constructor projection remain target importer policies, with no new
  Runtime Contract option or compiler semantic change. Record 14 admission checks,
  25 focused runtime tests and 64 saved-program cases. Document the subsequent
  checked Propagatable declaration and its unchanged conditional-output ABI
  (five admission checks). Document Option/Result authoring, checked constructor
  and conditional-output projection, readonly adapters and invalid defaults;
  12 admission cases, 41 focused runtime tests and 64 saved-program cases pass.
  Document descriptor source admission, inherited snapshot layout and the checked
  vector read view, and NativeMemory intrinsic authoring (five admission checks,
  28 runtime tests and a saved allocation program). These importer policies
  introduce no Runtime Contract option. Document the subsequent System.Fault
  source wrapper and unchanged terminal guest-failure boundary (three admission
  cases, seven runtime tests and a verified Unicode failure program). Record the
  Func declaration-family boundary (six admission cases, 28 delegate tests and the
  Raven delegate sample); runtime invocation remains unchanged. BindingFlags now
  uses a normal Raven enum declaration with checked target enum lowering (seven
  admission cases and the flags/filtering sample pass). Record the checked empty
  Object/UnionAttribute declarations and their unchanged marker ABI (nine admission
  cases and the saved generic-union program pass). Record managed-array source
  storage and iteration-signature projection (eight admission checks, 25 runtime
  tests and four saved array programs pass). Document removal of the obsolete
  TypeOf<T>.Of target helper in favor of typeof, its rebuild requirement, complete
  source-body ownership and the deferred Object.GetType preview candidate.

- **2026-09-19:** Deconstruct exact value receivers on a local copy without boxing.
  This fixes InvalidProgramException for ordinary .NET ref structs and preserves
  value-copy mutation semantics. All 31 focused deconstruction/ref-field checks
  pass, including narrowed reference and null inputs. No target policy is added.

- **2026-09-19:** Keep editor metadata references explicit when MetadataImportOptions
  selects a CLI reference universe. Do not inject host Raven support assemblies.
  An ordinary .NET reference regression fails before the fix; all 65 workspace
  integration tests pass on .NET 10. No neoCLR-specific configuration is introduced.

- **2026-09-19:** Preserve CLI enum backing-field SpecialName/RTSpecialName flags in
  final PE metadata when the host emitter masks reserved bits. An independent .NET
  PE-metadata regression failed before the correction; all 13 focused enum/target-core
  checks pass. No Runtime Contract configuration or target-specific policy changes.

- **2026-09-19:** Resolve unqualified generic constructors when the current namespace
  also contains a nongeneric type of the same name. Preserve all accessible arities
  during candidate selection; invalid constructor and constructed-alias arities now
  report RAV0305 instead of silently emitting an error expression. The independent
  .NET regression returned 0 before and 42 after; 78 focused checks pass. No Runtime
  Contract option or target-specific policy changes.

- **2026-09-19:** Recognize assignment when a direct call forwards an out parameter
  to a callee's out parameter. Source generic and ordinary .NET metadata calls now
  compile and execute; conditional/deferred calls still require assignment on all
  paths. No Runtime Contract or target-specific rule changes. All 41 focused
  parameter semantic/runtime checks pass; the forwarding regression failed before.

- **2026-09-19:** Resolve configured unit types from their named reference assembly,
  so a same-named source type cannot shadow RuntimeUnitContract validation. Preserve
  ordinary source lookup; cover independent .NET metadata identity and execution.
  All 19 focused unit/target-core checks pass; the new regression failed before the fix.
- **2026-09-19:** Document the neoCLR importer's checked String/Error source-authoring
  boundary, existing Runtime Contract configuration, opaque storage and receiver
  projection, rejected allocation/mutation, and validation scope. No compiler code
  changes; this target-specific documentation remains on the experimental branch.

- **2026-09-19:** Resolve generic interface base lists in the interface's own scope,
  including interfaces nested in classes or interfaces. Preserve type-parameter
  identity in semantic symbols and emitted CLI metadata without target-specific
  Runtime Contract settings. All 87 focused resolution, interface, accessibility
  and constrained-hierarchy checks pass, including independent .NET metadata regressions.

- **2026-09-17:** Add an opt-in RuntimeTypeOfContract for context-owned typeof
  acquisition. Bind to the configured descriptive interface and emit
  Current.GetTypeInfoFromHandle; reject invalid/partial contracts with RAVT003.
  Preserve ordinary .NET System.Type behavior, compiler-internal type tokens and
  immutable option copies. Project properties select assembly, interface and context.
  This experimental contract remains on the neoCLR feature branch.
  All 23 focused tests pass, including source/referenced providers, operations,
  hidden implementations, invalid shapes and the unchanged .NET typeof baseline.


- **2026-09-15:** Preserve generic array elements using typed CLI access for both
  source type and method parameters. Correct generic stores, reads, array literals
  and indexed iteration; an unconstrained parameter is not necessarily a reference.
  Six .NET execution cases cover integers, references and wide values under default
  and explicit-core metadata options; all 14 focused array/metadata tests pass.

- **2026-09-15:** Emit imported generic method calls with source type or method
  parameters when an explicit CLI metadata core is configured. Preserve open
  MethodSpec arguments through metadata references instead of mixing reflection
  loading contexts. Four .NET execution cases pass with default and explicit
  System.Runtime options (12 focused tests total). No runtime-specific policy.

- **2026-09-15:** Accept explicit generic self-construction such as Box<T>(value)
  inside Box<T>, including qualified names. Preserve omitted-argument inference and
  constraint validation. Four new .NET execution cases cover default and explicit-core
  emission; all 17 focused generic/signature tests pass. No target-specific policy.

- **2026-09-14:** Construct bare empty member-union cases before passing them to
  carrier constructors, including returns and explicitly typed local initializers.
  Imported cases use their ordinary CLI constructors without requiring Raven case
  metadata. Twenty focused union/generic/unit checks pass with .NET execution.

- **2026-09-14:** Resolve referenced sibling types when source extends their namespace,
  including constructor expressions and generic type arguments. Preserve source-first
  lookup and ordinary CLI metadata behavior; 20 focused namespace/generic checks pass
  with independent C# reference execution in ordinary and explicit-core modes.

- **2026-09-14:** Rewrite imported generic member calls in the emitting method
  context, preserving source type parameters on constructed owners and method
  arguments. Independent C# contract execution passes under ordinary and explicit
  metadata-core emission; all 16 focused target-core/unit checks pass.

- **2026-09-14:** Treat emitted generic parameters as source signature components
  when constructing imported target-metadata types. Open signatures such as Box<T>
  use persisted signature types instead of mixing reflection contexts. Sixteen focused
  target-core/unit checks pass, including ordinary .NET execution against an independent
  C# generic contract. No target-specific interface names or policy are introduced.

- **2026-09-14:** Preserve generic unit-return call results instead of synthesizing a
  second value, and pop them exactly once when discarded. Cover generic methods,
  methods on generic types and no-result wrappers under ordinary .NET, explicit-core
  and selected ValueTuple emission. All 22 focused unit/void/assignment checks pass.
  This resolves the previously recorded generic unit-result invocation defect.

- **2026-09-14:** Rewrite generic method specifications through their element method
  when projecting a RuntimeUnitContract; selecting a unit contract no longer crashes
  emission of ordinary generic calls. Default and ValueTuple-target execution tests
  pass (12 focused checks). Record the separate generic unit-return invocation issue
  rather than claiming that generic storage coverage proves every call shape.

- **2026-09-14 (Runtime Contracts):** Adopt the reusable unit-value contract
  integrated independently into Raven main as `2d17199a1`. Keep nominal Void selection and its
  metadata checks on the experimental branch. Ordinary void calls remain stackless;
  consumed calls and unit literals use the selected empty value type, with no
  synthesized Unit in target output. Document configuration, semantic/emission
  boundaries and limitations in the compiler documentation. General regression
  coverage executes default Unit and selected ValueTuple generic storage on .NET.
  All 13 focused unit/call emission checks pass. Require compiler-affecting changes
  to update both Raven and the affected runtime integration documentation.

- **2026-09-14 (neoCLR experiment):** Synchronize reviewed Raven main fixes through
  `f70ba5026`, including indexer access, imported union patterns, metadata identities
  and empty-array capability discovery. Preserve opt-in target contracts, generic
  array projection and nominal Void arguments on this branch. All 120 focused
  synchronization checks and four generic-array integration programs pass. Updated
  the old factory expectation and isolated overlapping test-library identities.

- **2026-09-14 (neoCLR experiment):** Project public methods and properties from the
  configured generic array shape, preserving metadata owners and interface dispatch.
  Shape members take precedence over inherited names; constructors stay unavailable.
  Preserve nominal System.Void type references in generic metadata arguments while
  ordinary no-result returns remain CLI void. The generic-array callback/property
  integration executes four neoCLR samples; 25 focused compiler checks pass. These
  target experiments remain separate from main. Main's independent void-call stack
  fix is cherry-picked as `5c32d1d06`.

- **2026-09-14:** Report unresolved function return annotations even when the method
  signature was bound before diagnostic traversal. Invalid namespace-function
  signatures now prevent emission instead of silently producing Object returns.
  Tests cover qualified/imported Result annotations and unresolved return/parameter
  annotations using ordinary .NET references; no target-specific policy is added.

- **2026-09-14:** Include referenced namespace functions and constants in qualified
  lookup when source declarations extend that namespace. Qualified and imported
  calls now use the same merged namespace. Regression coverage uses ordinary .NET
  reference metadata with and without a local namespace declaration; all 284
  namespace/import tests pass. No target-specific policy or configuration is added.

- **2026-09-14:** Resolve the optional empty-array factory from target metadata.
  Empty collection expressions targeting arrays or IEnumerable<T> retain
  System.Array.Empty<T>() when available and otherwise allocate an empty array.
  No host-only factory reference or target-specific policy is injected. Regression
  coverage checks metadata and execution with .NET 10/.NET 11 references, with
  and without the factory, under ordinary and target-metadata emission.

- **2026-09-14:** Correct stack-result tracking for void calls and discarded unit
  calls. Returning a void invocation no longer emits a pop for a nonexistent value.
  The regression reproduces and executes under ordinary and target-metadata .NET
  emission; this fix does not introduce target-specific policy. All 39 focused runtime
  checks and 21 initial regression/return-diagnostic checks passed.


- **2026-09-14:** Synchronize general Raven main fixes into the neoCLR experiment
  for the next preview, including the attribute-emission correction found by the
  main stability audit. Preserve experimental target behavior and add the independent
  CLI metadata regressions alongside the experimental fixtures. All 42 focused
  synchronization checks passed.

- **2026-09-14:** Treat qualified type names in `is` patterns as type tests rather
  than values to compare. Preserve explicit generic arguments for imported Raven
  union cases, check their arity/constraints, and use the semantic extraction type
  for target-core pattern locals. Constructed unions project declared member-case
  parameters from their carrier, preventing open variant types during pattern emission.
  Both active and inactive cases are covered for ordinary member unions and Raven-produced
  unions; no target-specific policy changed. All 272 focused checks and the
  .NET 10/.NET 11 build/run matrix passed.

- **2026-09-14:** Require indexed access for indexer properties. Dot completion no
  longer offers metadata indexer names such as `Item`, and `items.Item` no longer
  binds as an element without arguments. `items[index].` retains element-member
  completion; ordinary parameterless properties named `Item` remain accessible.
  Indexer symbols remain discoverable through metadata APIs but are not referenceable
  by name. This is a general compiler fix; no framework-specific mapping is involved.
  All 440 completion/indexer/property/semantic-model checks passed, including cold
  and already-bound queries and imported interface indexer execution.

- **2026-09-14:** Select the metadata core library from the supplied assembly that
  defines the root `System.Object`, using its full identity rather than the host's
  core name. This keeps imported structs classified as value types and prevents
  fallback paths for another framework version from selecting the wrong core.
  Retain the host fallback when no supplied reference defines the root type.
  Regression coverage checks .NET 10/.NET 11 classes and structs, generic
  signatures, exact metadata core identity and execution of emitted assemblies.
  All 33 focused checks, the full baseline (5,515 reported passes), and the
  .NET 10/.NET 11 build/run matrix passed.

- **2026-09-14:** Support shorthand deconstruction of imported member unions:
  `.Case(...)` resolves a unique member from the scrutinee, while an in-scope
  generic `Case(...)` infers its closed arguments from the carrier. Preserve the
  requirement to import unqualified variant types. Ordinary .NET regressions
  cover target-typed, imported and qualified forms, inactive cases, and repeated
  matching with a mutating value-type deconstructor. All 219 focused checks and the
  .NET 10/.NET 11 build/run matrix passed.
  Target-core emission now keeps closed semantic carrier/variant locals, preserves
  primitive CLI signatures and by-reference wrappers, and retains assembly scopes
  after replacing temporary method references. Imported Raven union-case calls use
  their actual metadata container rather than the logical carrier. The bare type-pattern
  follow-through is recorded above; independent boxing optimizations remain deferred. All 291 focused
  metadata/pattern/by-reference checks and the .NET 10/.NET 11 build/run matrix
  passed.

- **2026-09-14:** Preserve imported generic interface implementation declarations
  during target-core emission, including implicit/explicit methods and property
  accessors. Normalize temporary references in MethodImpl records as well as calls,
  retain their assembly scopes, and encode primitive generic arguments with CLI
  element codes. Regression tests compile against a reference-only library, inspect
  metadata and execute interface dispatch on .NET. All 54 focused checks and the
  .NET 10/.NET 11 build/run matrix passed.

- **2026-09-14:** Support reference-library generics containing application classes
  and structs during target-core emission without mixing reflection contexts or
  emitting self assembly references. Correct ordinary .NET field access on generic
  constructions containing unfinished source types. Regression coverage uses a
  reference-only library and its separate executable implementation, including
  arrays and nested generic arguments. All 42 focused metadata/attribute/generic
  checks and the .NET 10/.NET 11 build/run matrix passed.

- **2026-09-14:** Fix a regression from target metadata type resolution reaching
  custom-attribute serialization. Keep runtime types for attribute constructor/value
  encoding while retaining metadata types for target signatures. Primitive and enum
  attribute regressions now pass; 39 focused checks passed. A clean-main audit passed
  5,493 baseline tests and built/ran 173/172 standalone samples, but exposed four
  NanoFramework attribute failures and a separate MacCatalyst/Xcode prerequisite
  failure. After the correction, all four NanoFramework projects build and all 38
  eligible project executables run successfully. The MacCatalyst prerequisite remains
  unresolved; do not claim a full green release gate. The corrected compiler also
  passed the .NET 10/.NET 11 build/run matrix.

- **2026-09-14:** Preserve metadata constructor proxies when converting method groups
  to closed generic delegates during target-core emission. Avoid mixing host and
  metadata-context types while retaining the delegate's target identity and signature.
  After the attribute regression correction, all 55 combined focused checks pass.

- **2026-09-14:** Preserve closed generic field metadata during target-core emission,
  including instance reads and static reads/writes. Retain the generic definition's
  field signature and closed declaring type; remove temporary proxies from the final
  assembly. Recorded that general fixes, including those benefiting .NET Framework
  and NanoFramework, belong on main while neoCLR integration remains experimental.
  All 22 focused checks and the .NET 10/.NET 11 build/run matrix passed.

- **2026-09-14:** Preserve closed generic method specifications in target-core
  emission, including concrete method arguments, generic definition signatures and
  their assembly scopes. This fixes metadata-context mismatches for metadata-only
  generic calls without introducing experimental target policy. All 27 focused
  checks and the repository .NET 10/.NET 11 build/run matrix passed.

- **2026-09-14:** Preserve reference-only generic constructor signatures during
  target-core emission using temporary tokens removed from the final assembly.
  This fixes a compiler-host/metadata-context type mismatch without changing default
  constructor resolution. All 26 focused checks and the .NET 10/.NET 11 build/run
  target matrix passed. Cleaned up completed integration and superseded experiment
  branches after checking that their history is preserved in main or the active experiment.

- **2026-09-14:** Preserve reference-only closed generic types during target-core
  emission instead of trying to load them into the compiler host. Retain generic
  definition parameters in member references, nested value-type flags and by-reference
  proxy parameters. This independently reviewed fix adds no experimental import policy;
  18 focused metadata and generic-invocation checks and the repository .NET 10/.NET 11
  build/run target matrix pass.

- **2026-09-14:** Preserve pointer types when rebuilding metadata method references
  for a target core library. Native `void*` parameters no longer fail emission.
  This general fix uses the existing EmitOptions contract; no neoCLR target policy
  is added. Regression coverage checks ordinary and retargeted emission; all 53
  focused metadata and pointer checks pass.

- **2026-09-14:** Integrate the general namespace-metadata fixes independently of
  the neoCLR experiment: resolve TopLevelAttribute from supplied reference metadata
  and include referenced namespace functions/constants in completion. The regression
  uses ordinary .NET references and default compilation options, with no experimental
  metadata-import or target-core configuration. Keep experimental target behavior on
  its feature branch. Validation: 47 focused namespace tests and the 5,490-test
  broader baseline passed, with no failures or skips.

- **2026-09-14:** Integrate general binding, dispatch and completion corrections
  from the neoCLR experiment: inherited interface indexers respect accessor hiding
  and ambiguity, virtual/abstract implementations retain dispatch flags, method
  groups dispatch correctly while base calls stay direct, value property setters
  mutate original storage, returned-expression members retain their receivers,
  nested enum flags retain context, and constructor semantic queries resolve scopes.
  Added independent .NET fixtures; nine pre-fix failures become 32 passing checks.

- **2026-09-14:** Integrate reviewed numeric and pointer-signature fixes from the
  neoCLR experiment without its target configuration. Preserve fixed-width
  conversion ranges and unsigned magnitudes, NaN comparison behavior, unsigned
  division/remainder/shifts and array loads; require implicit conversions for
  operator applicability and substitute generic pointer elements. The ordinary
  .NET regression set reproduces 12 failures before the fixes and passes all
  122 checks afterwards. After both integration batches, the broader baseline
  passes 5,489 tests with no failures or skips.

- **2026-09-14:** Merge the validated general-fix main branch into the neoCLR
  experiment, keeping main as its base. Preserve experimental Void coverage and
  retain the default-options namespace regression from main. No compiler source
  behavior changes in this synchronization; experimental policies remain branch-only.
  Fifty focused synchronization regressions passed.

- **2026-09-14:** Resolve namespace-container TopLevelAttribute from supplied
  reference metadata before host runtime types, preserving namespace functions in
  separately compiled target libraries. Completion now includes imported namespace
  functions and constants instead of requiring source syntax declarations. Existing
  namespace-import options and accessibility rules remain in effect. Added a
  reference-only marker regression covering emission, consumer binding and completion.

- **2026-09-14:** Let evaluated projects select the emission core with
  RavenTargetCoreAssemblyName and CompilationOptions.WithTargetCoreAssemblyName.
  Normal Emit/rvnc calls resolve it from the explicitly supplied metadata core;
  RAVT003 rejects inconsistent selection or conflicting emission options. Preserve
  option copies and the existing public constructor signature. Explicit metadata
  targets now resist service/CLI host-reference injection and host-derived core-shim
  or runtime-async defaults. Default .NET targeting is unchanged. Covered by target
  metadata/configuration tests, a normal compiler-driver regression, the .NET 10/11
  target matrix and independent neoCLR compile/import/execute checks.

- **2026-09-13:** Resolve inherited interface indexers with substituted element
  types. Respect more-derived accessor declarations without exposing a hidden
  setter, and reject ambiguous inherited indexers. Includes metadata-interface
  binding/emission regressions; applies to normal .NET and alternative targets.

- **2026-09-13:** Allow alternative targets to project vector interfaces from a
  configured generic array class in reference metadata. Element substitution and
  inherited interfaces drive conversions and extension lookup; malformed shapes
  do not invent vector interfaces. Default .NET behavior and indexed loops remain
  unchanged. The configured generic shape now resolves to ordinary vector semantics
  in source annotations and imported signatures, including indexing, nested arrays,
  typeof and interface member access. Includes emitted-signature, opt-in/invariance,
  source/imported-array and evaluated-project regressions.

- **2026-09-13:** Preserve pointer signatures when rewriting metadata-only method
  references for target frameworks. Native void-pointer parameters and returns
  no longer fail target metadata emission. Includes a metadata-only API regression;
  this does not change native numeric or pointer conversion rules.

- **2026-09-13:** Add target-configurable array covariance through
  CompilationOptions.AllowArrayCovariance and RavenAllowArrayCovariance. Disabling
  it rejects nonidentity array-element conversions in normal binding and editor
  diagnostics, including explicit casts and jagged arrays. Default .NET behavior
  is unchanged. Includes semantic and evaluated-project regression coverage.

- **2026-09-13:** Preserve unsigned operand semantics for primitive division,
  remainder and right shift. Emit the unsigned CLI forms using the converted left
  operand type; signed and floating operations keep their existing forms. Added
  executable UInt32/UInt64 high-bit regressions and signed-shift coverage.

- **2026-09-13:** Complete fixed-width implicit numeric conversions, following the
  C# conversion table for integral types, Char, Single, Double and Decimal. Preserve
  unsigned high bits when emitting UInt32/UInt64-to-floating conversions. Includes
  conversion classification, operator applicability and executable boundary tests.
  Native-sized conversion rules and other explicit-conversion gaps remain separate;
  newly applicable conversions can affect overload selection.

- **2026-09-13:** Require implicit operand conversions when selecting binary
  user-defined operators. An explicit numeric conversion no longer makes otherwise
  invalid mixed `ulong`/signed operations applicable through .NET numeric metadata.
  Explicit casts and supported implicit conversions remain accepted. Includes
  both operand orders, operator-family and user-defined-operator regressions.

- **2026-09-13:** Correct primitive relational emission for unsigned integers and
  floating-point NaN. Select unsigned comparison opcodes from converted operand
  types; inclusive floating comparisons invert unordered comparisons so NaN remains
  false. This target-neutral fix applies to ordinary CLR and experimental neoCLR
  compilation, with executable .NET boundary regressions.

- **2026-09-13:** Allow an alternative runtime to opt vector arrays into its selected
  Iterable contract through `RuntimeIterationContract.ArraysImplementIterable` and
  `RavenIterationArraysImplementIterable`. Array symbols, conversions and extension
  inference use the selected interface; rectangular arrays and default .NET targeting
  keep their existing contracts. Includes semantic and evaluated-project tests;
  give the metadata-dispatch test fixture a distinct assembly identity so combined
  framework suites do not load an unrelated iteration fixture.

- **2026-09-13:** Preserve generic metadata interface implementation signatures in
  target emission. MethodImpl declarations now use the existing semantic method
  proxy/normalization path, including scope tracking, avoiding persisted writer
  failures on generic return types. Regression tests execute interface dispatch
  under both ordinary CLR and target-metadata emission.

- Match imported member unions through their existing TryGetValue/Deconstruct
  contracts using target-typed case patterns and inferred imported case names.
  Known value receivers deconstruct without an intermediate box. Target metadata
  emission retains semantic local types, canonical primitive signatures and scopes
  of newly inserted member references.

- Resolve constructor method scopes during on-demand semantic queries, restoring
  qualified static-member completion inside instance and static constructors.

- Resolve interface and abstract method-group delegates virtually, while keeping
  explicit base method groups bound to the selected base implementation. Regression
  coverage checks invocation and null failure at binding under the ordinary CLR.

- Preserve declared abstract/virtual/override flags for implicit interface
  implementations instead of forcing a final virtual method. Covered for both
  ordinary and experimental target metadata emission.

- Experimental target metadata emission supports library generics containing
  application class/value types and keeps those arguments in the current module
  instead of adding an unresolved self-assembly reference. No target-specific type
  names are introduced; ordinary framework targeting retains its existing path.

### 2026-09-13

- Emit value-type property setters against the original receiver address with a
  nonvirtual call, rather than a temporary copy and callvirt. Added local and array
  element mutation regressions; class and extension-property dispatch stays intact.

- Keep member access on call/indexer receivers as expressions when an imported type
  shares the member name. Type-name lookup now requires a complete name chain; a
  regression covers a returned generic case Value property alongside a Value type.

- Load unsigned array elements with unsigned CLI instructions so widening Byte,
  UInt16 and Char preserves their magnitude instead of sign-extending high bits.
  Added execution regressions, including UInt32; applies to both target profiles.

- Preserve reference-only field metadata during retargeted emission, including
  closed generic owners and definition field signatures. Temporary field tokens
  are rewritten before saving, avoiding mixed host/target reflection types. Added
  a metadata regression; ordinary emission keeps its existing field resolver.

- Substitute generic arguments recursively inside native pointer signatures for
  constructed types and methods. Closed pointer returns and parameters no longer
  retain an open T; added symbol regressions and verified pointer semantics tests.

- Preserve enum target context through nested bitwise expressions, including
  parenthesized leading-dot members. Do not misparse a leading-dot parenthesized
  expression as a cast. Added ordinary CLR execution regressions for chained and
  grouped flag expressions; all enum code-generation tests pass.

- Emit empty array literals directly when targeting a separate core library instead
  of injecting the host Array.Empty factory. The target need not define that helper;
  ordinary CLR emission retains cached empty arrays. Added a target dependency regression.

- Preserve closed generic target-library calls as MethodSpec metadata when emitting
  against a reference-only target. Retain generic definition signatures and target
  assembly identities instead of resolving host framework implementations. Added
  a metadata regression; ordinary CLR emission keeps its existing resolver.

- Fix bridges from no-result functions to explicitly Void-returning delegates: only
  discard a Unit result when the emitted method signature produces a value. This
  prevents InvalidProgramException on ordinary CLR execution and supports the
  neoCLR completion-callback experiment. Added an observable execution regression.

- Preserve target-metadata constructor proxies when emitting function-to-delegate
  conversions. Reference-only generic delegate contracts no longer rebind through
  incompatible host reflection types. Added a retargeted metadata regression and
  verified ordinary CLR delegate declaration/execution coverage.

- Admit explicit casts between all fixed-width integral types, including signed,
  unsigned and Char types previously missing from conversion classification. Preserve
  source signedness when widening to 64 bits. Added observable narrowing/widening
  regressions; implicit-conversion policy and native integers are unchanged. Developed
  on the neoCLR experiment branch; the correction also applies to ordinary CLR output.

### 2026-09-12

- Preserve System.Void metadata identity inside generic arguments, including nested
  types and value/out parameters, while ordinary void returns still project to Unit.
  This fixes emission of imported Result<Void,E> calls in the neoCLR experiment; it does not enable Void
  generic execution on the .NET CLR. Added cache-order/type-identity regressions.

- Fixed discarded Void-output propagation for the selected alternative-runtime
  contract: statement lowering no longer leaves an unused value on the evaluation
  stack. Default .NET lowering is unchanged. The neoCLR bridge verifies a
  Result<Void, OverflowError> success/early-error program; 18 propagation tests pass.

- Added experimental RuntimePropagationContract and evaluated RavenPropagationAssemblyName/
  RavenPropagationInterfaceType project properties. Selected-target `?` validates the
  carrier protocol and propagates residuals without implicit exception capture; absent
  settings preserve default .NET behavior. Option copying and semantic reuse respect
  the selection. Target contract/project tests and existing propagation tests pass.

- Added evaluated RavenIteration* project properties for the opt-in runtime iteration
  contract, shared by workspace builds and the language server. Absent settings retain
  .NET behavior; partial settings remain explicit for binding diagnostics. Four project
  tests cover absent, default-member, custom-member and partial configuration. Recorded
  that future neoCLR cleanup must not change default CLR support.

- Added opt-in RuntimeIterationContract compiler options for alternative-runtime
  synchronous for loops. Binding validates the selected iterable/cursor interfaces
  and acquisition/advance/current signatures, reports RAVT001 for incompatible
  contracts and passes resolved symbols to existing codegen. Default .NET behavior
  remains unchanged; option copies and semantic-state reuse respect the contract.
  Documented the existing missing automatic iterator Dispose behavior as a separate
  correction to consider. Project switches, async/yield targeting and cleanup are
  not implemented by this change. Seven new tests and 34 existing iteration/target
  metadata tests pass.

- Added opt-in RavenMetadataCoreAssemblyName project configuration for explicit-only
  target metadata. Project loading disables automatic host framework references and
  the language server preserves that policy instead of adding Raven.Core/Macros.
  Default .NET project behavior is unchanged; target emission remains separate.
  Explicit-core projects also omit the inferred .NET TargetFrameworkAttribute source,
  so the host TFM is not stamped onto another runtime target.

- Retargeted emission now preserves reference-only metadata types, including closed
  generic carriers and nested cases, without loading target implementations into the
  compiler host. Metadata method proxies preserve byref parameters and definition
  signatures on constructed owners. Added generic signature/property/union extraction
  regression coverage. Retargeted metadata constructors now use temporary token
  proxies too, preserving closed generic case/carrier signatures without mixing host
  and target types. Proxies are removed from the final assembly; constructor metadata
  regression coverage was added. This remains a bounded alternative-target emission path.

- Added opt-in explicit-only metadata import through `MetadataImportOptions`, with
  a caller-selected metadata core assembly. Missing references no longer fall back
  to host assemblies in this mode; default .NET import behavior is unchanged.
  Import-policy changes prevent incremental context/state reuse. This is compiler
  API groundwork for restricted targets, not a complete alternative runtime target.

### Breaking changes

- Compiler API consumers must rebuild against the new `CompilationOptions`
  constructor signature; the added metadata-import argument is optional in source.

## 0.1.12 - 2026-09-12

### Breaking changes

- Removed `try? expression`. Use `(try expression)?` to capture exceptions and
  propagate one carrier layer. If the operand already returns a compatible
  carrier, propagate that layer explicitly with `((try expression)?)?`.
- `TryExpressionSyntax` no longer exposes `QuestionToken`; syntax factories
  and update methods accept only the `try` keyword and operand.

### Fixed

- Comparison patterns with variable operands now preserve the following match-arm arrow instead of parsing a lambda.

- Compound match guards preserve short-circuit evaluation and no longer emit invalid programs.

- Invalid member calls through `Option` or `Result` conditional access now report
  diagnostics instead of throwing an invalid-cast exception in the compiler.

- Propagation from inside an exception-protected expression now preserves its
  early return value, including explicit propagation through nested results.

## 0.1.11 - 2026-09-11

### Breaking changes

- None.

### Fixed

- C# `IUnionMembers` providers now define imported union cases, factory
  conversions, and pattern access through their nested interface. Generic
  providers preserve inherited parameters and nullable contents; optional
  accessors fall back to the provider's `Value`, not carrier-only members.

- Imported generic base types preserve and substitute their type arguments.
  C# closed generic families now support matching constructed cases, including
  reordered generic parameters, and report missing constructed cases correctly.

- Sealed interfaces now publish Raven's permitted-family metadata on both .NET 10
  and .NET 11, preserving closed-family information for Raven consumers and
  rejecting external implementations. Closed-family metadata also names hoisted
  generic cases by their emitted identities. C# closed-interface support remains unavailable.

- Standard `System.Union<...>` carriers now use native System.Text.Json union
  serialization when targeting .NET 11. The .NET 10 asset keeps its existing
  converter, JSON format, and case-selection behavior.

- .NET 11 closed class hierarchies now emit the framework `IsClosedTypeAttribute`,
  enabling C# exhaustive switches and opt-in System.Text.Json polymorphism.
  Raven recognizes C# closed hierarchies and rejects external direct derivation.

- Invalid inheritance from a static class reports its inheritance diagnostic
  without an unrelated missing-base-constructor error.

- Watched changes to macro source files now include open consuming documents in
  diagnostic refresh notifications after their macro references are updated.

- Classes whose implicit base call has no parameterless constructor now report
  a semantic error instead of crashing during emission. This includes explicit,
  primary, and synthesized default constructors.

- Referenced macro projects now prefer the selected compiler support assemblies
  over same-named package assets, preventing duplicate standard macro exports
  when repository and installed packages are both available.

- Semantic diagnostics now include parent binder scopes hidden by the top-level
  executable binder, restoring the error for file-scope code in libraries.

- Reading a by-reference parameter now loads the referenced value rather than
  its address. Writes and forwarded calls preserve the caller's storage, including
  generic swaps of value and reference types.

- Async error propagation with `use` now preserves suspension and disposes
  resources before returning a propagated failure. Both carrier `?` and
  `try? await` expose their early returns before async state-machine lowering.

- Async `use` resources are disposed before successful task completion, including
  explicit returns from exception handlers and resources acquired after an await.
  Hoisted resources now retain declaration order so cleanup runs in reverse order
  on completion, exceptions, and cancellation.
- Async delegate variables passed to `Task.Run` now select the payload-returning
  overload instead of unnecessarily nesting tasks. Delegate variance supports
  safe reference and nullable-return conversions, and equivalent generic
  signatures prefer the more specific declared parameter shape.
- List sequence-pattern captures now select the `IEnumerable<T>` constructor
  when materializing a slice, avoiding invalid captured lists when the capacity
  constructor appears first in metadata.
- Playground compilation works on single-threaded WebAssembly again: declaration
  access avoids unsupported semaphore waits while preserving cancellation checks.
- Incremental compilations no longer keep a chain of earlier compilations alive
  when reusing metadata and declaration state during editing. Unchanged reference
  metadata also remains reusable through parser recovery and full semantic rebuilds.
- Metadata method-parameter caching no longer prevents discarded reference
  assemblies and their metadata contexts from being garbage collected.
- Website publication now requires the Playground browser smoke suite, including
  a cold compile-and-run before any editor semantic queries.

## 0.1.10 - 2026-09-06

### Breaking changes

- Compiler API consumers must account for `FromKeyword` in yield syntax factories
  and the new `IYieldOperation.IsDelegating` property.

### Added

- `yield from source` delegates synchronous or asynchronous sequences in statement
  and expression positions, with element conversions and async cancellation-token
  forwarding. Delegation expressions evaluate to `unit` after completion.

- Added Roslyn-shaped Fix All support with document, project, and solution
  scopes, stable code-action equivalence keys, and a reusable batch provider
  that merges non-overlapping text changes.
- All built-in code-fix providers now opt into Fix All where they offer a
  repeatable correction, and the language server exposes document-wide fixes
  through the standard `source.fixAll` action.

- `.editorconfig` supports per-file `generated_code = true` or `false` analyzer
  classification, including live updates in the language server.
- Generated-code analyzer policies now recognize `GeneratedCodeAttribute` on
  source types and members, including callbacks and location-based reporting.
- Generated-code analyzer policies recognize conventional generated file names and
  leading auto-generated comments, with classification refreshed after header edits.

- Analyzers can configure source-generated tree callbacks and diagnostic reporting
  independently with `ConfigureGeneratedCodeAnalysis` and `GeneratedCodeAnalysisFlags`.
  Unconfigured analyzers retain the existing analyze-and-report behavior.

### Fixed

- Nested macro names inside declared Raven fragments now resolve their macro symbols for hover, including `markup!` inside `component!`.

- Concurrent editor requests no longer deadlock while declaration binding expands
  macros in another document, restoring outlines, hovers, inlays, and diagnostics
  in macro-backed projects.

- Core generation defines its union metadata attributes even when the compiler
  host already has Raven.Core loaded, preserving case binding after a rebuild.

- Constant hovers show `const` declarations and identify them as constants,
  including namespace-level `extern const` values.

- Async enumeration awaits enumerator disposal on completion, exceptions, and
  early iterator disposal, following C# iterator cleanup semantics.

- Opening a source file in a nested project omitted from the workspace solution
  now loads its containing project on demand, restoring sibling type lookup
  while respecting evaluated compile exclusions.

- Namespace function accessibility validation now tolerates parser recovery
  tokens in parameter lists, preserving diagnostics after local-symbol queries
  in malformed async-lambda code.

- Background project analyzer diagnostics skip busy semantic models and retry
  without caching an incomplete result, preventing waits behind editor requests.
- Releasing asynchronous semantic access no longer corrupts the caller's lock
  depth, preventing subsequent diagnostics from blocking after editor queries.

- Read-only source-generator documents now show compiler and analyzer diagnostics
  from the current project compilation and refresh them after source edits.

- Project analyzer diagnostics now include source-generated syntax trees, honor
  suppression directives in those files, and retry failed generated-tree analysis.

- Public workspace diagnostics now retry failed analyzer runs instead of caching
  partial results, matching the recovery behavior of editor analysis.

- Incomplete document and project analyzer runs are no longer cached or published
  as successful empty results. The editor preserves previous analyzer warnings
  through failures and cancellation, then replaces them after a successful retry.
- Analyzer diagnostics carry their origin into the language server, so external
  analyzer warnings survive compiler-only diagnostic refreshes too.

- Analyzer failure logs identify the analyzer, callback phase, exception, and
  affected document, including initialization failures. Repeated failures are
  counted without flooding logs, and incomplete runs are labeled explicitly.

- Retrying failed or canceled analyzer initialization no longer duplicates
  callbacks or retains concurrency settings from the unsuccessful attempt.

- Go to Definition opens source-generator output as a read-only, live Raven
  document, including hover and navigation back to handwritten source, without
  requiring generated files on disk.

- Source-generator builds honor `EmitCompilerGeneratedFiles` and
  `CompilerGeneratedFilesOutputPath`, with opt-in output under `obj` by default.

- Document diagnostics resolve qualified types from generated source before any
  hover or symbol query, avoiding false missing-type errors in generator consumers.

- Document diagnostics now validate attributes against declarations replaced by
  attached macros, preventing property attributes such as `[Required]` from
  being incorrectly rejected as class attributes after `#[Observable]`.

- Macros invoked directly in a type member list now participate in signature
  help, hover, definition, inlay hints, semantic coloring, and expansion
  previews, including Raven fragments inside their token-tree bodies.

- Hover, inlay hints, and semantic coloring no longer fail on argument-list
  macros such as `subscribe!(...)`. Hover resolves the macro name and ordinary
  symbols inside its arguments and callback.

## 0.1.9 - 2026-09-05

### Breaking changes

- None.

### Added

- Added the default `RAV9038` warning for ignored calls returning `Task` or
  `ValueTask`, including their generic forms. Await, return, store, or explicitly
  discard the task to make its handling clear.

### Fixed

- Empty partial-union diagnostics now consistently point to the first declaration
  in compilation source order, regardless of which file is queried first.
- Bare type names in expression statements now report a compiler error instead
  of the unused-result discard warning (`RAV9034`).

- Ordinary code completion now stays quiet inside comments and string or
  character text, including an unfinished opening quote. Completion remains
  available inside interpolated expressions and after member-access operators.
- Completion on an indented blank line now offers visible locals and statement
  keywords after a completed member expression, while preserving member
  completion when continuing an unfinished access on the next line.
- Completion now uses the identifier prefix before the caret when editing in
  the middle of a word, and preserves existing method argument lists instead
  of inserting duplicate parentheses.
- Accepting a completion now preserves leading indentation and comments by
  replacing only the identifier text.
- VS Code Outline now omits ordinary `const`, `let`, and `var` declarations;
  external constants declared with `extern const` remain visible.
- Hovering a property or field name in an object initializer now shows the
  assigned member instead of returning no hover or only its inferred type.
- Project-backed workspace loading now reuses MSBuild evaluation snapshots
  across reference discovery, recursive graph loading, and nested Raven macro
  builds. Imported project files and source changes invalidate the snapshot,
  while evaluation counters and elapsed time are available for performance
  verification.
- File-backed macro references now reuse the loaded plugin assembly and export
  discovery across consumers when the plugin and dependency content is
  unchanged. Macro instances remain consumer-local, changed binaries load in a
  new collectible context, and failed loads remain retryable.
- Language-server macro refreshes now reuse persistent shadow assemblies from
  unchanged compiler inputs instead of recompiling and only detecting the
  cache hit after emission.
- `RAV9037` now identifies the exact `Option` or `Result` state in which a
  partial extraction can throw, together with the cases that should be handled.
- Hover presentation now treats types with primary constructors like every
  other type: a type hover shows the compact type identity, while a constructor
  call hover shows the parameter list without constructor accessibility.
- Repository sample build and run matrices now propagate the target-specific
  `Raven.Core` assembly together with the repository compiler host. Nested
  Raven project references no longer fall back to the host framework's core
  assembly when their `LanguageTargets` override is intentionally removed.
- `RAV0501` now names each inaccessible constituent type in a public
  constructed contract instead of blaming the whole constructed type. This
  applies across return types, parameters, properties, events, indexers, base
  types, generic constraints, and macro signatures. For example,
  `Result<ItemId, ItemIdError>` identifies `ItemIdError` when that error union
  is the inaccessible component.

## 0.1.8 - 2026-09-04

### Breaking changes

- None.

### Added

- Added a code action that generates throwing stubs for missing interface
  methods, properties, and indexers.
- Added the default `UnsafeUnwrapAnalyzer` (`RAV9037`) warning for partial
  `Option` and `Result` extraction through `Unwrap`, `UnwrapOrThrow`,
  `UnwrapError`, and `Expect`.

### Fixed

- Closed generic overrides now compare their emitted CLR return shape as well
  as Raven nullability. An unconstrained `T?` instantiated with a value type
  correctly overrides through the underlying value-type ABI, while a true
  `Nullable<T>` return remains distinct. This restores the `Raven.Core`
  `Option` and `Result` JSON converters on `net10.0`.
- The greenhouse Native AOT sample now talks to SCD4x sensors through a small
  direct `System.Device.Gpio` I2C driver instead of the reflection-heavy
  `Iot.Device.Bindings` and UnitsNet dependency chain. Its isolated package
  cache is explicitly restored before compiler validation, and Native AOT
  publishing is warning-free without suppressing trim diagnostics.
- Stable release preparation now consumes the standard `Unreleased` breaking-
  change scaffold before opening the versioned section, avoiding duplicate
  headings in generated changelog entries.
- Full and incremental parser recovery now preserve closing braces around
  incomplete argument and parameter lists, escaped text in interpolated strings,
  and stray union-body braces. Malformed union payload lists no longer crash
  semantic binding, and declaration-unstable edits use a logged full semantic
  rebind so undo cannot retain stale overrides or lose top-level declarations.
- Parser recovery now retains unexpected tokens and their boundary whitespace in
  the syntax tree. Malformed edits no longer shift later source positions, so
  diagnostics and language-service responses remain aligned with unchanged code
  and recover correctly after undo.
- Portable PDB emission now inserts the missing debug-information rows for
  abstract and interface methods before assembly-reference rewriting. This keeps
  later sequence points and local scopes attached to their actual methods, so
  breakpoints reliably bind and stop in multi-file applications.
- Match exhaustiveness once again treats inferred payload bindings as complete
  when matching imported cases inside their generic union, without regressing
  nested-union coverage.
- Inconsistent accessibility is now rejected with `RAV0501` across primary
  constructors and promoted properties, delegates, inherited types, namespace
  functions, union payloads, constructed signature types, and protected APIs
  that expose internal types.
- Standalone file-based applications opened in the language server now activate
  the standard `Raven.Macros` compiler plugin as well as referencing its metadata.
  Their editor compilation includes `Raven.Core` and the generated Prelude,
  matching one-shot script compilation.
- Language-server project loading now isolates nested NuGet restores from the
  MSBuild instance registered in the server process, preventing SDK assembly
  mismatches when a workspace-level `global.json` selects a different .NET SDK.
- Match exhaustiveness now recognizes qualified parameterless union cases nested
  inside constructed generic union cases, including across source and metadata.
- Union declarations now report an error when a body-form union has no cases or
  a parenthesized union has fewer than two variant types.
- Source-declared `ToString` overrides on records and unions now retain their
  bodies instead of being replaced by synthesized structural formatting, and
  overrides with incompatible return nullability report `RAV0307`.
- Parser recovery during live editing no longer loops at end-of-file for incomplete
  enum declarations, throws when an incrementally reparsed type is removed before a
  newline, or places stray separator tokens directly in typed member lists. This
  keeps completion, diagnostics, semantic tokens, and document symbols responsive
  while declarations are being typed.

## 0.1.7 - 2026-09-02

### Breaking changes

- None.

### Added

- Language-server workspaces now use standard `.sln` and XML `.slnx` files to
  group Raven projects, including projects referenced by relative paths outside
  the opened folder, while retaining recursive project discovery when no usable
  solution grouping exists.

### Fixed

- Language-server workspaces now reload evaluated Raven projects when imported
  MSBuild `.props` or `.targets` files change, keeping project options and
  package properties in sync with `dotnet build`.
- Hover signatures for properties, fields, and events with unresolved declared
  types now preserve the authored type annotation instead of displaying the
  compiler's internal error type.
- Hovering an unresolved name in a type position no longer presents the
  compiler's internal error-type symbol as Quick Info; the unresolved-name
  diagnostic remains the user-facing explanation.
- Type arguments are now resolved independently when their enclosing generic
  type is unresolved, so semantic features still recognize known types in
  annotations such as `MissingGeneric<KnownType>`.
- The target-framework release gate now stops when a representative project
  fails to build instead of continuing with stale binaries.

## 0.1.6 - 2026-08-29

### Breaking changes

- None.

### Fixed

- Native PE files included in MSBuild reference sets no longer crash compilation
  as invalid managed metadata. This restores Raven ASP.NET Core template builds
  on Windows, where the framework reference set includes native hosting modules.
- Release installation verification now fails immediately when a Windows native
  command fails, preventing compiler or template failures from being reported as
  a successful workflow run.

## 0.1.5 - 2026-08-28

### Breaking changes

- None.

### Added

- Added namespace-scope `[class: ...]` declarations for applying attributes to
  synthesized `NamespaceMembers` classes. A blank line distinguishes the scope
  declaration from an attribute attached to the following member, and the form
  works consistently in root, file-scoped, block-scoped, and nested namespaces.
- Extended the MyServiceBus RabbitMQ showcase with the consumer-method API from
  `Sundstrom.MyServiceBus.RabbitMq` 0.1.0-preview.5. An attributed Raven
  namespace-level request function demonstrates message, consume-context, and
  cancellation-token binding, a `Task<TResponse>` result, and automatic
  assembly scanning.

### Fixed

- Attributes on namespace-level functions and constants now emit only on their
  declared method, return value, parameter, or field target instead of leaking
  onto the synthesized `NamespaceMembers` type.

## 0.1.4 - 2026-08-28

### Breaking changes

- None.

### Added

- Added a MyServiceBus and RabbitMQ showcase with dependency-injected Raven
  consumers, tuple deconstruction of message records, publish/subscribe,
  request/response, async shutdown, and a Docker broker helper.

### Fixed

- Language-server project loading now consumes the current NuGet assets file
  before using the direct-package cache and falls back to restore when a package
  declares dependencies. Transitive compile references are therefore available
  to diagnostics, hover, and other semantic features instead of producing false
  missing-import errors and expensive fallback binding.
- Async methods now support one or more `await` expressions in `catch` and
  `finally` blocks. Classic lowering emits verifiable generated state machines,
  while .NET 11 runtime async preserves the same return and exception behavior
  without synthesizing a state-machine type.

## 0.1.3 - 2026-08-26

### Breaking changes

- None.

### Added

- Added an experimental declarative MAUI component sample. Its `component!`
  and `maui!` macros generate ordinary `ContentView`, `BindableProperty`, CLR
  property, event, and native child-collection APIs; support XAML-style text
  conversion and embedded Raven expressions; project collection-comprehension
  controls; and provide XML/Raven editor regions without a separate UI runtime.

### Fixed

- Explicitly typed field initializers now apply method-group-to-delegate
  conversion instead of emitting the delegate's default value.
- Nested type lookup now respects the authored generic arity consistently in
  type syntax, qualified expressions, aliases, attributes, and semantic-model
  queries, for both source and referenced metadata types, including
  expression-shaped construction through a generic metadata container. An
  omitted type-argument list remains open for Raven's generic constructor
  inference, while an explicit list selects its exact arity.
- Fixed member lookup through base classes for object initializers, `with`
  expressions, inherited content properties, and static members accessed
  through derived types. This restores ordinary .NET inheritance behavior for
  framework controls and Raven-authored class hierarchies.

## 0.1.2 - 2026-08-26

### Breaking changes

- SDK-supplied implicit imports are now enabled by default. Existing projects
  with names that collide with the imported `System` namespaces or standard
  `Result`/`Option` cases can receive new ambiguity diagnostics. Set
  `ImplicitImports` to `disable` or remove individual `Import` items to retain
  the previous scope.

- Aligned generated project preludes with the .NET SDK model. `Raven.Sdk` now
  contributes its defaults as removable MSBuild `Import` items and
  `ImplicitImports` controls SDK-supplied imports.
- Added `Raven.Sdk.Web`, a lockstep Raven project SDK that composes
  `Microsoft.NET.Sdk.Web`, supplies ASP.NET Core and `Microsoft.Extensions`
  implicit imports, and preserves MVC application-part generation without a C#
  CodeDOM provider.
- Added an isolated Pico W nanoFramework DHT22 and SH1106 sample that reads GP2
  every two seconds and continuously refreshes the displayed temperature without
  involving Wi-Fi, HTTP, or LED status behavior.

## 0.1.1 - 2026-08-25

- Fixed browser Playground compilation of Raven unions, including the built-in
  macro forms sample, by emitting Raven-owned metadata without unsupported
  WebAssembly reflection APIs.

## 0.1.0 - 2026-08-24

- Fixed stable release preparation so version updates preserve historical
  architecture decision records instead of rewriting their original context.
- Fixed Raven project output closure so compiler-discovered runtime dependencies
  are copied even when their compile-time references are not marked copy-local.
- Fixed built-in bitwise operators and compound assignments through pointer
  members so they emit valid IL and read and write the pointed-to field, while
  preserving numeric promotion for smaller integral operands.
- Fixed standalone compiler dependency setup so `Raven.CodeAnalysis` remains
  available when the optional standard macro library has not been built or
  installed alongside the compiler.
- Fixed semantic analysis of unresolved fluent local-initializer chains so
  diagnostics terminate instead of repeatedly retrying the same failed local
  type-inference paths.
- Extended the Pico W nanoFramework Wi-Fi sample with manual and
  `nanoFramework.Iot.Device.Ssd13xx` SH1106 OLED paths that display a retrieved
  public IP address, including the complete I2C/graphics deployment closure.
- Fixed RavenDoc source-link generation in linked worktrees and other
  hermetic environments, including relative or missing source directories.
- Fixed clean-checkout compiler builds so syntax, bound-tree, symbol, and
  diagnostic sources generated during the build are included in the same
  compilation instead of requiring a second warm build.
- Simplified iterator control flow to `yield value` and bare `return`. The
  C#-style `yield return value` and `yield break` forms and their syntax and
  operation API nodes have been removed; old source receives direct migration
  diagnostics.
- Fixed sync and async iterators so every yielded expression is checked against
  the declared element type. Invalid implicit narrowing is now diagnosed, and
  an available explicit conversion is surfaced to editor tooling instead of
  being silently applied during emission.
- Added a manifest-driven Release IL gate for representative standalone and
  project samples, with target, assembly, coverage, verifier, and runtime
  evidence recorded for the bootstrap freeze.
- Fixed async state-machine lowering so expressions nested inside comparison,
  range, guarded, union-member, and deconstruction patterns remap instance and
  captured receivers through their synthesized fields.
- Fixed ILVerify reference resolution for cross-target compilation by supplying
  the selected target runtime's implementation closure, including framework
  internals such as `System.Private.Xml.Linq`, instead of the compiler host's
  runtime assemblies.
- Fixed repository dependency discovery so Release compiler invocations select
  Release Raven.CodeAnalysis and Raven.Macros fallbacks instead of silently
  mixing in Debug assemblies.
- Fixed constrained generic-math operators to emit calls to their static
  interface contracts instead of invalid primitive numeric IL over type
  parameters.
- Added an aggregate project-sample runtime gate that executes every ordinary
  executable with repository artifacts, enforces timeouts, records auditable
  reports, and requires reviewed build-only reasons for non-runnable workloads.
- Fixed verifiable emission for reference-constrained generic values used by
  nullable declaration patterns, null returns, and default values. These paths
  now use CLR-verifiable typed locals, boxed null tests, and `initobj` defaults.
- Fixed synthesized `Equals(object)` for generic record classes so casts and
  locals use the constructed self type rather than the open generic definition.
  Generic record equality now executes correctly and emits verifiable IL.
- Fixed repeated generic substitution when nested union cases were re-anchored
  under a constructed carrier. Generic cases such as `Ok<T[]>` now remain
  `Ok<T[]>` instead of becoming nested arrays, and `try` expressions returning
  generic `Result` carriers emit verifiable conversion metadata.
- The qualified pre-bootstrap foundation will ship as the stable `0.1.0`
  release. Release preparation now transitions the current preview line to
  `0.1.0`, while bootstrap stage tags remain independent identities. Release
  and bootstrap gates require both build and runtime evidence for standalone
  and executable project samples, with reviewed reasons for non-runnable cases.
- Fixed static interface implementation conformance and emission. Missing
  static contracts are now diagnosed, and valid implementations receive the
  method-override metadata required for generic static dispatch and verifiable
  `IPropagatable` implementations.
- Fixed static interface contracts without bodies so they emit as abstract
  static virtual methods rather than invalid empty method bodies. This makes
  generic static contracts such as `IPropagatable.FromResidual` verifiable IL.
- Added Raven-authored `json!` and `xml!` standard-library macros. They produce
  strongly typed `JsonObject` and `XElement` expressions, use Raven's
  `$identifier` and `${expression}` splice forms, surface caller-scope Raven
  fragments, validate completed literals with `JsonDocument` and `XDocument`,
  and project their envelopes to JSON/XML editor services. A new data-literal
  sample demonstrates platform interop and escaping.
- Fixed emitted framework implementation references to use the target runtime's
  identities rather than the compiler host's identities. This keeps assemblies
  targeting .NET 10 loadable when Raven itself runs on .NET 11, including APIs
  such as framework collections and LINQ to XML that use forwarded framework
  types. Union contracts and marker attributes are likewise resolved from the
  target `Raven.Core` rather than the host runtime.
- Fixed metadata loading for assemblies whose emitted custom-attribute scopes
  refer back to the containing assembly, preventing recursive assembly-symbol
  construction when consuming Raven-authored union metadata.
- Raven project builds now copy explicit macro runtime dependencies even when
  the same assembly also appears among compiler references. The project-sample
  harness defaults to the repository targets and .NET 11 compiler host, with an
  explicit switch for testing the separately installed SDK.
- Unused-value analysis now counts caller variables referenced by ordinary
  Raven fragments inside macro bodies.
- Fixed generic-name lookahead so a less-than comparison before a block cannot
  consume a greater-than operator from a nested statement as a type-argument
  terminator.
- Fixed incremental editor binding so top-level function signatures wait for
  deferred source imports, preserving union parameter types, union patterns,
  and pattern payload locals during diagnostics and hover queries.
- Fixed TextMate fallback colorization for attribute targets such as
  `assembly`, lexical keywords such as `typeof`, and `not` in `is not`
  patterns.
- Raven project publishing now reuses project-reference outputs already known
  to MSBuild instead of also publishing the compiler's intermediate runtime
  copy of the same assembly.
- Added session-isolated repository development launchers for a Raven terminal,
  an installed VS Code extension using repository toolchain paths, and a built
  repository extension running in an isolated Extension Development Host.

## 0.1.0-preview.14 - 2026-08-23

- Compact macro declarations can now opt into explicit carrier combinations and
  token-body requirements with `MacroCarrier`. The standard `timer!` macro uses
  this to add `timer! message { ... }` while retaining `timer! { ... }`; message
  templates preserve normal Raven interpolation and reserve literal `{time}`
  for the elapsed duration.
- The VS Code extension now reports its toolchain provenance at activation and
  through **Raven: Show Toolchain Information**, distinguishing repository and
  installed extension hosts, the exact language-server source, the installed
  SDK, and each workspace's `global.json`-selected project SDK.
- Language-server handlers now bind explicitly to `MediatR.Unit`, keeping VS
  Code extension packaging compatible with the .NET 11 SDK.
- Playground metaprogramming showcases now separate typed parenthesized calls,
  declaration-shaped forms, and the standard attached, token-body, quote, and
  statement-shaped macro forms into focused runnable examples.
- The standard `timer!` macro now publishes its complete body as an ordinary
  Raven block fragment, restoring symbol hover and the other compiler-backed
  editor features inside its braces.
- Macros can now use `ExpressionSyntax<T>` as a semantic boundary contract in
  addition to the existing expression syntax-category contract. Typed inputs
  retain the authored immutable expression and its bound type, reject
  incompatible arguments before execution, and compose with nested macro
  invocations. Typed outputs bind the ordinary expansion and reject results
  that are not implicitly convertible to `T`. Class-authored providers expose
  the equivalent output promise through `ExpressionResultType`; the checked-in
  Blazor Markup sample now promises `RenderFragment`, while Query remains
  untyped until its source- and selector-dependent result can be inferred.
  Macro hover presents a declared result as `T` rather than the infrastructure
  facade `ExpressionSyntax<T>`, and infers the bound expansion type when no
  result contract is declared.
- The compiler no longer records or copies assemblies from the installed .NET
  shared framework as application-local runtime dependencies. Rebuilding after
  removing a runtime-dependent macro now clears the stale dependency manifest.
- Language-server builds and VS Code extension packages now carry the matching
  `Raven.Macros` assembly. Project loading can therefore activate standard and
  referenced macro providers in isolated editor hosts, restoring macro DSL
  completion, classifications, and embedded-language projections.
- `quote!` now implements expression parsing, splice recognition, diagnostics,
  and syntax rendering wholly in the Raven-authored `Raven.Macros` library.
  Macro authors can parse equal-width body projections while retaining source
  positions, and `RavenQuoter` now exposes node source overrides that preserve
  surrounding trivia. The transitional compiler-hosted quote implementation
  has been removed, and `compile!` reuses the Raven implementation.
- `compile!` now validates its delegate type argument and constructs its
  runtime-compilation expression in the Raven-authored `Raven.Macros` library.
  The macro design now records contextual expected-delegate and explicitly
  typed-lambda inference as future, non-heuristic directions.
- `Error` now performs its union inspection, `System.IError` base-list rewrite,
  duplicate-message diagnostics, and generated `Message` and `Cause` property
  construction wholly in the Raven-authored `Raven.Macros` library. The final
  compiler-hosted C# implementation for the Error macro family has been
  removed.
- `ErrorMessage` now validates its string expression and containing `#[Error]`
  union wholly in the Raven-authored `Raven.Macros` library, demonstrating an
  attached macro that reports diagnostics and intentionally returns an empty
  expansion.
- `sha256Digest!` now implements constant inspection, canonical formatting,
  hashing, and syntax construction wholly in the Raven-authored
  `Raven.Macros` library through the public `MacroArgument` constant contract.
- Macro authors can now read source-relative text files through public
  dependency-tracked context APIs and construct safely escaped Raven string
  literals with `MacroSyntax.StringLiteral`. `embedFileContent!` now implements
  its expansion wholly in the Raven-authored `Raven.Macros` library instead of
  delegating to a compiler-hosted C# helper.
- Freestanding macros now preserve their source envelope through explicit
  parenthesized, expression-header, token-tree, and declaration carrier syntax
  nodes. Class-authored macros can select accepted carrier kinds and whether a
  trailing token body is forbidden, optional, or required. Expression-header
  carriers accept one ordinary Raven expression in expression or statement
  position, including keyword aliases such as `match! value { ... }`, without
  reclassifying postfix `!` followed by an operator or member access.
  Declaration carriers now preserve a reusable Raven-shaped header containing
  declared type parameters, parameters, either a base list or return type,
  standard `where` constraints, an optional `permits` clause, and an optional
  token body. Generic arguments on the macro name remain distinct from type
  parameters introduced after the carried declaration name.
- Member completion in a macro block fragment now resolves assignment targets
  through fragment-local semantic state instead of querying the outer semantic
  model with detached syntax. Typing `.` on the right side of an assignment
  therefore shows receiver members on the first request instead of falling back
  to statement keywords until completion is reopened.
- Inferred-type inlays now include variables introduced by match patterns inside
  macro fragments, including visible-range requests that start within a
  declaration macro body. Committed document edits also request a fresh inlay
  pass so newly added argument-name hints do not remain hidden behind translated
  cached hints.

## 0.1.0-preview.12 - 2026-08-22

- Added declaration-level capability clauses for function-shaped token-tree
  macros. Uniform clauses such as `completion by CompleteDsl` and
  `fragments by DslSyntax.GetFragments` make generated adapters implement the
  existing optional macro service interfaces and forward to ordinary namespace
  or qualified static functions. Existing class-authored macros and provider
  APIs remain unchanged. A new `macro-capabilities` sample demonstrates
  expansion plus keyword, token-kind, highlighting, fragment, symbol,
  completion, and embedded-language services without introducing a service
  class.
- Added compiler-owned, position-preserving embedded-language projections for
  token-tree macros. `IMacroEmbeddedLanguageProvider` identifies the target
  language and supplies projected body text; Raven validates identical length
  and line breaks, caches the result, and contains optional-provider failures.
  The checked-in Markup macro now exposes an `html` projection that retains the
  markup envelope while masking embedded Raven expressions. The VS Code
  extension mounts it as a virtual HTML document, asks VS Code's existing HTML
  provider for standard element, attribute, and closing-tag completions plus
  HTML hover, maps ranges back to Raven source, and merges them after Raven's
  semantic tooling. Nested `markup!` inside a reported macro block uses the same
  position-based projection lookup, while reported embedded Raven fragments
  retain ownership of completion and hover inside their spans.
- Added compiler-owned completion contributions for token-tree macro DSLs.
  `IMacroCompletionProvider` reports editor-neutral items with body-relative
  replacement spans and optional Raven symbols; the compiler maps, orders, and
  failure-isolates them before the language server presents them. The checked-in
  Markup macro now completes incomplete Blazor component tags and properties,
  while embedded Raven expressions retain native completion and standard HTML
  catalog completion comes from VS Code's virtual-document integration.
  Completion requests now propagate cancellation into macro
  providers, and the language server triggers completion on `<` and spaces.
- Macro block fragments now honor their reported body-relative spans instead of
  reparsing the complete token-tree body. Structured declaration DSLs can expose
  multiple independent Raven blocks and receive native hover, completion,
  classifications, inferred-type inlays, and semantic binding in each region.
- Macro-fragment semantic queries now prefer exact compiler symbol mappings,
  including target-typed arguments and inferred pattern declarations, instead
  of falling back to an enclosing invocation. Fragment results are authoritative
  to language services, so detached syntax is not rebound through the outer
  tree, and target-typed lambda declarations are stable across incremental cache
  histories. The Proto.Actor DSL also projects its generated `IContext` into
  fragment scope so `context.Respond(...)` participates in native binding,
  hover, and completion.
- Semantic tokens for macro documents now wait for the current compiler semantic
  snapshot instead of caching a syntax-only result when completion, inlays, or
  other work temporarily owns semantic access. Macro-provided keywords and
  fragment classifications therefore remain stable while editing, and token
  caches also track cross-file project snapshot changes.
- Added a framework-free browser application type to `rvn init` and
  `Raven.Templates` as `browser`/`raven-browser`. It composes Raven with
  `Microsoft.NET.Sdk.WebAssembly`, publishes a normal static browser bundle,
  demonstrates a typed JavaScript method call, a JavaScript-to-Raven delegate
  callback, and a named Raven method discovered through `getAssemblyExports`
  via a built-in Raven `[JSImport]`/`[JSExport]` source generator, and includes
  a runnable sample plus a documented macro-based direction for evolving typed
  Raven imports and exports. Mutable value-type receiver calls now preserve
  mutations required by the low-level WebAssembly marshalling API without
  misinterpreting preloaded conditional-access values as managed addresses. The
  WebAssembly direction now tracks browser and WASI as
  sibling host stories, including future WIT mappings and browser-hosted WASI
  experiments for server-shaped applications.
- Macro-fragment editor queries no longer publish speculative nested expansion
  diagnostics or register their synthetic expansion trees as authored document
  state. Declaration-shaped component macros therefore remain valid while
  inlays, completion, and classifications inspect a nested expression macro,
  including after blank-line edits. Declaration carriers are also covered as
  members at compilation-unit and file-scoped-namespace scope, distinct from
  Raven's supported top-level statement macro form.
- Fixed VS Code language-server resolution so a packaged extension does not
  silently use an older automatically discovered SDK server, which could
  invalidate macro expansion diagnostics after otherwise harmless edits.
- Statement- and expression-form `if`, including pattern conditionals, now
  accept an optional contextual `then` keyword. It clearly separates the
  condition from an unbraced branch and permits statement bodies on the same
  line without reserving `then` as an identifier elsewhere. The keyword is
  primarily intended for expression-form conditionals; statement support keeps
  the syntax symmetric. Macro token streams also preserve custom keyword kinds
  for `then` and other non-reserved Raven keywords, so existing token-tree DSL
  clauses remain compatible.
- `Option<T>` parameters may now use `.None` as their default argument. Raven
  emits a dedicated parameter-metadata marker and reconstructs the active
  `None` case for omitted arguments, including calls across assembly references,
  without treating the union carrier's CLR default state as `None`.
- The Greenhouse Monitor sample can now read live CO2, temperature, and
  humidity telemetry from an SCD40/SCD41 sensor connected to a Raspberry Pi
  over I2C, while retaining simulated telemetry as its default mock source.
- The public Web API showcase now demonstrates passing a Raven `func` lambda
  directly as an ASP.NET Core route handler. The component-macro showcase now
  mixes an ordinary Raven statement with its nested `markup!` expression, and
  the static documentation highlighter presents the known `component!` and
  `markup!` showcase aliases as contextual keywords.
- Inferred local type inlays now work inside Raven macro fragments, including
  declaration-shaped block fragments such as `component! Greeting(...)` where
  `let x = 42` is presented as `let x: int = 42`.
- Unary `+`, `-`, and `~` now apply .NET-style integral promotion to `sbyte`,
  `byte`, `short`, `ushort`, and `char` operands, producing an `int` result.
- The release procedure and installation-workflow dispatch form now state that
  public installation verification must wait until the published packages are
  restorable from a fresh NuGet.org-only cache, because its project and template
  checks restore `Raven.Sdk` and `Raven.Templates`. Merely seeing the version in
  NuGet's flat-container index is not treated as sufficient propagation. The
  documented post-publication checklist also separates immutable release
  publication, package propagation, installation verification, and the
  `main`-only GitHub Pages deployment.
- The website workflow now fetches release tags before deriving provenance, so
  a post-release `main` deployment advances to the next unreleased preview line
  instead of labeling the already published version as unreleased.

## 0.1.0-preview.11 - 2026-08-20

- Identifier-bearing declaration macro carriers now appear once under their
  authored name in the VS Code outline, while identifier-less member macro
  invocations remain omitted and generated implementation members stay hidden.
- Published documentation, Playground, RavenDoc references, and experimental
  component-macro sites now show one shared version and source commit in their
  footers. Untagged builds are identified as unreleased, while an exact release
  tag marks the matching immutable build as released.
- The parser now represents declaration-shaped freestanding macro carriers such
  as `component! Foo(x: int) { ... }` with a dedicated syntax node, preserving
  modifiers, the declared name, declaration parameters, and the lossless body
  at compilation-unit, namespace, and type-member scope. A macro parameter of
  type `FreestandingMacroDeclarationSyntax` selects this carrier, while an
  independent `IMacroTokenStream` parameter projects its body. Declaration
  carriers now participate in descriptor resolution, expansion-category
  validation, namespace/type declaration discovery, expanded documents, and
  source-authored macro lowering. The HTML/Blazor showcase uses the
  `component` alias of `FunctionComponent` to compose an ordinary Raven body
  with a nested `markup!` macro. The showcase names the provider `MarkupMacro`,
  retains `Html!` as a compatibility alias, and presents the sample as a
  macro-authored DSL over ordinary Blazor infrastructure.
- Declaration-shaped macro bodies can now be exposed as ordinary Raven block
  fragments, with typed header parameters projected into the fragment as
  parameter symbols that preserve navigation back to the header. Compiler and
  language-server queries now carry those fragments through nested macros for
  completion, hover, go-to-definition, and semantic coloring. Resolved macro
  aliases such as `component!` and `markup!` are contextually presented as
  contextual keywords after macro resolution, while canonical macro names
  retain the distinct macro classification. The browser Playground now
  requests the same compiler-owned semantic classifications and overlays them
  in Monaco, so visible aliases receive the same keyword color there as in
  language-server clients.
- Lambda diagnostics now reject missing expression bodies, report incompatible
  explicit and tail returns at the returned expression, and publish actionable
  source ranges through the language server.
- Language-server project reloads now preserve the last successfully loaded
  solution when a transient project edit or restore failure prevents the
  replacement project from opening, and retry on the next relevant file event.
- Enum-member signatures and hover text now show the member's underlying
  constant value, while enum-valued parameter defaults retain target-typed
  displays such as `= .Rising`.
- The language server now reloads projects when an external `dotnet restore` or
  `dotnet build` updates `obj/project.assets.json`, allowing newly added package
  references to recover after a failed or racing editor-side project reload.
- Editing an unused import now invalidates the stale grey diagnostic on that
  import line only, while unused-import diagnostics on untouched lines remain
  visible until refreshed analyzer results arrive.
- Small-document inlay hints now recompute immediately after committed edits,
  preventing stale inferred labels from lingering while typing.
- Bare locals, parameters, properties, and non-constant fields are no longer
  accepted as implicit runtime value patterns; use `== value` for an explicit
  comparison or a binding keyword to capture the matched value.
- Inferred type inlays now include collection-comprehension targets authored in
  Raven macro fragments reported through the current fragment-provider API.
- Extern constants now retain `extern` in symbol signatures and hover text, and
  namespace-scoped constants and `let`/`var` declarations now appear alongside
  other members in the editor outline.
- Macro terminology now follows procedural-macro conventions: application kind
  is `Freestanding` or `Attached`. Freestanding macros use function-like syntax
  at any grammar position permitted by their declared result; attached macros
  occupy attribute-like positions on existing declarations. The public
  freestanding support types are now `FreestandingMacroContext` and
  `FreestandingMacroExpansionResult`.
- Macros now have one stable method-shaped declaration ABI: a hidden nominal
  definition type owns generic parameters, its designated `Expand` method owns
  any number of caller-supplied or compiler-injected parameters, and binding,
  execution, signature help, hover, and referenced-project metadata consume
  that same canonical signature. Compiled providers use the erased
  `IMacroExecutor` boundary, while the existing `macro` authoring syntax is
  unchanged. Legacy category-specific providers are normalized to an executor
  at registration, so compiler expansion now has one dispatch path; the
  standard `query!` provider uses that boundary directly. Authors may also use
  an ordinary `IMacroDefinition` class whose unconstrained designated `Expand`
  method supplies the canonical signature; Raven lowers generic and
  non-generic definition classes to direct erased entry points without
  reflective expansion. Source edits to a definition's generic or `Expand`
  signature rebuild its registered descriptor so unchanged consumer documents
  immediately receive updated binding and editor information.
- Raven project compilation avoids a redundant SDK evaluation when the target
  framework and configuration are already supplied, skips local macro
  activation assemblies for pure macro libraries, avoids duplicate framework
  references, and reuses documentation symbol collection. In the standard
  macro library workload, a measured net11 compiler invocation fell from about
  140 seconds to 11 seconds.
- Named `func` declarations now accept `_` discard parameters. Discarded
  parameters preserve their argument slots and types without introducing a
  usable body name or producing the unused-parameter diagnostic, which allows
  overrides and interface implementations to explicitly ignore contract
  parameters.

## 0.1.0-preview.10 - 2026-08-16

- Concurrent pattern-loop diagnostics and semantic queries no longer
  recursively hash binder-owned local symbols.
- Lock statements now preserve the runtime scope for
  `System.Threading.Monitor`, preventing .NET 11 executables from looking for
  the non-forwarded type in `System.Runtime`.
- Postfix `?` propagation is now extensible through Raven.Core's
  `IPropagatable<TSelf, TOutput, TResidual>` contract. Custom classes, structs,
  records, and unions can define output extraction, residual extraction, and
  enclosing-carrier reconstruction; `Result` and `Option` implement the same
  protocol. Custom-carrier `expr?.Member` syntax propagates the receiver before
  accessing the output member.
- Union symbols now expose their complete alternative-type set as `Variants`.
  The former `CaseTypes` API has been removed so `case` consistently names the
  body-form declaration syntax, while variants may be declared by either
  parenthesized types or `case` declarations.
- Raven SDK builds now recompile when the selected compiler toolchain path
  changes, even when a newly installed SDK's files have older timestamps than
  existing project output. This prevents stale union assemblies from retaining
  .NET 11 `System.Runtime` contracts after a project is retargeted to .NET 10.
- Raven scripts and the `rvn repl` now load the standard generated prelude, so
  common namespaces and extensions such as LINQ are available without explicit
  imports, matching regular Raven projects.
- Compiler diagnostics emitted during `dotnet build` and `dotnet run` now stay
  on a single MSBuild-compatible line, so the .NET CLI forwards the actual Raven
  errors and warnings instead of showing only the final `RAVENBUILD` failure.
- Result-returning application entry points now resolve constructed `Ok` and
  `Error` cases consistently for source and referenced `Raven.Core.Result`
  carriers. `Error` writes its payload to standard error and returns exit code
  `1`; `Result<(), E>.Ok` returns exit code `0`.

## 0.1.0-preview.9 - 2026-08-14

- Added a guarded release procedure that derives one monotonically increasing
  `0.1.0-preview.N` version, validates all current documentation and package
  references, requires the tagged commit to have passed the full Main CI gate,
  records package provenance, and rejects duplicate immutable NuGet versions.
  Every push to `main` now runs the complete ordered build, baseline,
  runtime/emission, and language-server suites. Distribution reuses that result
  and runs only release-specific packaging and smoke checks.

- Removed a stale union semantic test for the reflection-era friendly-type-name
  helper and aligned conversion diagnostics coverage with the explicit-cast
  hint emitted alongside an incompatible assignment. Unused-variable analyzer
  registration coverage now also includes macro declarations, and Raven.Core
  `Result.ToString()` coverage matches the reflection-free union display
  contract.

## 0.1.0-preview.8.1 - 2026-08-14

- Added a Pico W nanoFramework Wi-Fi/HTTP LED sample whose deployment wrapper
  securely prompts for compile-time SSID and password constants, builds the
  direct device-only networking calls, and packages the complete compact-assembly
  closure for wire-protocol or UF2 deployment. Its managed networking package
  snapshot matches the current `PICO_RP2040_W` preview firmware's native
  checksums. Wire-protocol deployment now rejects the legacy
  `RP_PICO_W_RP2040` firmware, which loads the Wi-Fi assembly but exposes no
  wireless adapter, before prompting for credentials or rebuilding the image.
  Hardware guidance now records the Pico W family's single-band 2.4 GHz
  requirement and the observed status-4 IP-address timeout on a non-compatible
  network, followed by immediate success on a 2.4 GHz network. The LED remains
  off during the blocking network operation so steady high now indicates only
  a successful HTTP response. Its network workflow now returns an exhaustive
  union whose failure cases preserve network details, HTTP status, or safe
  exception details instead of encoding outcomes as integer constants. Its VS
  Code launch task now prompts for masked Wi-Fi credentials and stages the full
  compact assembly closure expected by the nanoFramework debugger. Its build
  and deploy scripts accept `--repo-compiler` to rebuild and select the compiler
  from the current checkout instead of reusing the compiler bundled with the
  installed SDK.

- Synthesized union `ToString()` now builds the carrier and case representation
  directly from the statically known union shape. It no longer emits runtime
  `System.Type` inspection or reflection-based display-name helpers. Closed
  generic type arguments are intentionally omitted from the display (for
  example, `Result.Ok(42)`), while strings and characters remain quoted through
  ordinary runtime type tests. Restricted targets such as `netnano1.0` can also
  disable structural `ToString()` synthesis entirely and inherit the runtime
  default without affecting Raven.Core builds.

- Direct numeric conversions to or from metadata enums now normalize through
  the enum's declared underlying type before Reflection.Emit runtime-type
  resolution. Target-only enums therefore support conversions such as
  `(int)WifiNetworkHelper.Status` without requiring the target assembly to be
  loadable in the compiler host.

- Explicit external-constant overrides now take precedence over project
  `RavenConstant` defaults regardless of command-line argument order. This
  prevents SDK project defaults from replacing values supplied by deployment
  tooling, such as the Wi-Fi SSID and password embedded in a device image.

- External metadata method calls no longer require the target assembly to be
  loadable in the compiler host. When Reflection.Emit cannot materialize a
  target `MethodInfo`, emission now preserves the compiler method symbol and
  replaces its temporary IL operand with a target `MemberRef` before writing
  the PE. This first metadata-token path allows nanoFramework Wi-Fi and HTTP
  APIs to be called directly from Raven without a C# bridge.

- Runtime async now follows the target runtime capability, matching Roslyn's
  .NET 11 model. It remains enabled by default for `net11.0`, falls back to
  classic state-machine lowering for `net10.0`, and can be disabled in SDK
  projects with `<UseRuntimeAsync>false</UseRuntimeAsync>`. Capability
  detection requires the complete `AsyncHelpers` contract because .NET 10
  exposes an earlier experimental form without the entry-point handlers.
  General awaiters now lower through the runtime suspension helpers instead of
  synchronously calling `GetResult`; this includes `Task.Yield()`.

- Fixed .NET 11 compiler hosts leaking host-only runtime APIs into net10.0
  output. Net10 unions now bind their `IUnion` compatibility contract from
  Raven.Core instead of `System.Runtime`, and async entry-point bridges use the
  target-compatible awaiter pattern when `AsyncHelpers` is absent from the
  selected target framework.

- Included both XML and Markdown symbol documentation for Raven.Core and
  Raven.Macros in NuGet packages and standalone SDK archives. Raven tooling
  prefers Markdown and falls back to XML, while C# and other .NET consumers
  continue to receive standard XML documentation. Constructed and substituted
  metadata symbols now preserve their definitions' documentation, and generic
  method documentation IDs follow the standard .NET arity convention.
  Documentation caches now reload when an assembly or sidecar is replaced at
  the same output path, so editor sessions do not retain an older fallback.

- Fixed clean Raven.Core bootstrap builds so `RavenEmitCoreTypesOnly` cannot be
  overwritten by a previously emitted Raven.Core reference. Multi-targeted
  compiler builds no longer load the net10.0 core library as a reference while
  rebuilding that same library. Distributed compiler hosts now also prefer
  their version-matched local CodeAnalysis and Macros assemblies over any
  development outputs that happen to be reachable from their filesystem path,
  and accept those host-targeted libraries when compiling for a newer .NET
  target framework.

- Standardized the distributable Raven toolchain on .NET 11. The standalone
  SDK, NuGet Project SDK, analyzers, language server, and VS Code extension now
  carry .NET 11-hosted tooling, while Raven library packages retain their
  target-specific assets so the toolchain can continue to build net10.0 and
  net11.0 applications. Emission now also retargets reflection-derived assembly
  identities to the selected target framework's reference assemblies.

- Migrated repository sample projects to the NuGet-resolved `Raven.Sdk` and
  centralized their SDK version in `global.json`, so samples use the same
  project-system contract as distributed Raven applications without requiring
  a globally installed Raven SDK.

- Aligned Raven templates with the .NET CLI's lowercase `--framework` option
  and made net11.0 the default for console, class-library, and Web projects in
  the .NET 11 distribution. Package and installation validation now builds Web
  projects and verifies nanoFramework `.pe`, `.pdbx`, and `.bin` artifacts;
  package validation also starts the Web app and checks its HTTP response.

- Fixed macro token queries to share the semantic model's fragment-region
  snapshot instead of invoking fragment providers again for the same syntax.

- Fixed Raven project-reference loading so command-line builds consume the
  referenced project's MSBuild-built output as metadata, matching the normal
  .NET build model, while workspaces retain source project references for live
  analysis and navigation. Generated Raven class libraries can therefore be
  consumed without merging their source into the application's assembly or
  hiding its `Main` entry point. Dependent workspace compilations and diagnostic
  caches are now invalidated when a referenced project changes. Package
  validation also runs and publishes a Raven consumer and exercises the same
  generated library from C#.

- Added the NuGet-resolved `Raven.Sdk` MSBuild Project SDK on top of
  `Microsoft.NET.Sdk`. Generated projects now pin the matching Raven SDK and
  build through ordinary `dotnet restore`, `build`, `run`, and `publish`
  commands without machine-specific compiler paths. The SDK adds lockstep
  implicit `Raven.Core` and `Raven.Macros` packages, and failed builds retain
  Raven diagnostics without printing the complete compiler reference command.

- Added a lockstep `Raven.Templates` NuGet template package for normal
  `dotnet new` usage. Console, class-library, ASP.NET Core, and .NET
  nanoFramework templates now share their canonical project content with the
  corresponding `rvn init` scaffolds; package validation installs and renders
  all variants in an isolated .NET CLI home, builds each result, and executes
  the console application.

- Fixed project compilation on Windows when the intermediate output path ends
  in a directory separator, and diagnose executable file-scope code in every
  source file when more than one file contributes top-level statements.
  `rvn init` now creates `src/Main.rvn` with an explicit `func Main` for console
  projects and a declaration-only source file for class libraries.

- Fixed installed `rvn build`, `rvn run`, and `rvn clean` commands so canonical
  `Raven.Sdk` projects own their MSBuild target selection instead of receiving
  a command-line `LanguageTargets` override. This preserves the .NET SDK's
  reference-assembly configuration across incremental `dotnet run` builds and
  avoids missing `refint` outputs. `rvn init` also emits a standard TFM.

- Fixed SDK installers to accept checksum manifest paths both with and without
  a leading `./`, and normalized future release manifests to use bare asset
  names. Added a separate manual post-publication workflow that exercises the
  public SDK installers across all release targets and installs the public VSIX
  into clean VS Code instances on Windows, Linux, and macOS.

- Bundled the VS Code extension host and its runtime dependencies into one
  production JavaScript entry point. VSIX packages now include repository and
  MIT license metadata, exclude development dependencies and intermediate
  outputs, preserve the source manifest version during release packaging, and
  resolve with no production npm audit findings.

- Fixed clean-checkout SDK packaging by bootstrapping the Release compiler host
  before Raven-authored Release projects are built, and using that
  host-compatible compiler while cross-publishing target-architecture SDKs.

- Added lockstep NuGet packaging for `Raven.Core`, `Raven.Macros`,
  `Raven.CodeAnalysis`, and `Raven.Analyzers`, including package metadata,
  symbols, isolated local-feed validation, GitHub release assets, and manual
  matching-tag NuGet.org publication through Trusted Publishing. Distribution
  runs and both publication operations require explicit workflow choices.
  Package validation executes a distributed macro and loads a distributed
  analyzer through the standard NuGet analyzer asset convention.

- Separated documentation-site validation from publication. Relevant pull
  requests continue to build the complete website, while pushes to `main` no
  longer deploy it; GitHub Pages publication requires a manually dispatched
  workflow with an explicit `publish_site` choice.

- Added the opt-in `PreferLoopOverWhileTrueAnalyzer` (`RAV9036`) and a code fix
  that replaces unconditional `while true` statements with `loop`.

- Added explicit Debug and Release compiler optimization policies. Release
  project builds now run an ordered pipeline of specialized bound-tree
  rewriters, beginning with conservative pattern algebra, Boolean-expression
  and comparison simplification and literal branch pruning. Release omits
  debug-only IL padding except for stable visible sequence-point anchors, so
  portable PDBs remain valid for symbol consumers. Debug remains the unchanged
  default path, shared semantic lowering stays configuration-neutral, and the
  evaluated MSBuild `Optimize` property can override the configuration default.

- Reduced default analyzer noise by keeping only correctness and safety checks
  enabled automatically. Built-in analyzers are grouped by diagnostic kind,
  with nonessential members opt-in through individual names or
  `category:<kind>` in `RavenEnabledAnalyzers`; `all` enables the full optional
  set.

- Added lightweight compiler-backed hover signatures to the browser
  Playground for resolved identifiers and members.

- Added indeterminate progress bars for Playground startup and compiler
  operations so disabled controls are not the only indication of work.

- Added diagnostic start locations to the Playground problems list.

- Made header-brand destinations consistent across DocFX, RavenDoc, the
  Playground, and the component-template showcase. Standalone applications
  keep their own root while combined-site builds explicitly point at the
  parent Raven documentation root.

- Diagnosed unresolved types in both tuple-style and field-style union case
  payloads. Hover signatures now preserve the authored unresolved type name,
  including qualified names, and reserve `<Error>` for declarations without
  usable source type syntax.

- Preserved portable PDB symbols while normalizing or retargeting emitted
  assembly references. Final assemblies now retain a matching CodeView identity
  and executable source sequence points, allowing debuggers such as the .NET
  nanoFramework VS Code adapter to bind Raven breakpoints to the selected line.

- Fixed SDK builds so conditionally evaluated `RavenConstant` items are
  forwarded to the compiler process instead of being used only for incremental
  invalidation. Updated the nanoFramework deployment guidance with the
  published RP2040 firmware package names and the tested `nanoff` 2.5.162
  macOS UF2 and device-discovery workarounds.

- Added expression forms of the macro contribution constructs `expand`,
  `replace`, and `introduce`. They can now be used directly in `match` arms and
  other macro expression positions while retaining their standalone statement
  forms; macro lowering, validation, semantic classification, and control-flow
  analysis recognize both shapes. Unused-local and unused-parameter analysis
  now treats macro declarations as callable owners and observes contribution
  operands in either form.

- Added expression forms of `break`, `continue`, `yield`, `yield return`, and
  `yield break`, including labeled `break` and `continue` targets. These forms
  can be used directly in `match`, `if`, null-coalescing, and other expression
  positions, with abrupt branches integrated into type joins and control-flow
  reachability analysis.

- Made member-access completion receiver-aware: value and literal receivers now
  show only referencable instance members, excluding nested types and generated
  backing/accessor symbols, while type receivers retain static members and now
  include accessible nested types.

- Moved Playground completion, compilation, and emitted-program execution into
  a persistent .NET 11 Web Worker so compiler work no longer stalls Monaco's UI
  thread. Raven's semantic access gate now avoids unsupported blocking waits in
  single-threaded WebAssembly runtimes while retaining synchronization when
  multithreading is available.

- Made Playground completion appear immediately after member-access dots and
  automatically after a short, meaningful Raven identifier prefix, while
  keeping compiler requests bounded and out of comments and strings and
  preserving manual Ctrl+Space completion. Standalone `dotnet run` now stages
  documentation-owned snippets before static web assets are prepared, avoiding
  an empty-manifest startup crash.

- Added stable Playground links for public examples, documentation-owned
  snippets, and inline shared source. Only bundled example and snippet IDs can
  opt into automatic execution; invalid links now fall back to Hello World
  with an inline explanation, and documentation snippets remain separate from
  the Playground's visible example picker.

- Made `dotnet build` package `netnano1.0` executables into compact `.pe`,
  `.pdbx`, and complete deployable `.bin` artifacts while staging the compact
  dependency closure for the official nanoFramework VS Code debugger. Added
  checked-in build, launch, and attach configurations, plus a getting-started
  guide covering firmware selection and direct `nanoff` UF2 and wire-protocol
  deployment without sample utility scripts.

- Fixed pattern matching over type parameters constrained to sealed hierarchies
  so permitted subtype patterns bind correctly and covering every permitted
  leaf is exhaustive. Parenthesized union carriers now also extract their active
  member before evaluating a typed property pattern and its whole-value
  designation, while matching the carrier type itself remains valid.

- Updated active .NET 11 samples to target the Preview 7 SDK and matching
  Microsoft ASP.NET Core and OpenAPI packages. The vehicle-costs sample retains
  its compatible EF Core/Npgsql Preview 6 pair pending a Preview 7 provider,
  and the runtime-async sample now selects the Preview 7 SDK explicitly.

- Fixed fresh builds of referenced Raven compiler-plugin projects so nested
  macro compilation inherits the compiler's `Raven.CodeAnalysis` and
  `Raven.Macros` support references. Removed tracked VehicleCosts bisect
  fixtures that were being discovered as samples and leaking into the parent
  project's default source glob.

- Added a distributable Raven `netnano1.0` MSBuild target profile. Standard
  `Microsoft.NET.Sdk` Raven projects now need only select `netnano1.0`, add
  normal device package references, and declare application settings; Raven's
  build assets supply the nanoFramework target identity, core library, metadata
  processor, and reduced-runtime compiler defaults. Direct `rvnc` project
  compilation also recognizes the target and its canonical NuGet assets. Both
  the Blinky and temperature/union/GPIO probes now use concise `.rvnproj` files
  and normal PackageReference restore.

- Added the first SDK-style `netnano1.0` Raven project path. Alternative-runtime
  projects can suppress host framework references and select their target core
  library through MSBuild properties; the compiler and language server preserve
  that evaluated reference surface. The Pico-family Blinky sample now restores
  ordinary nanoFramework `PackageReference` items, builds through its
  `.rvnproj`, and packages the result as an `NFMRK2` image.

- Made synthesized record and union formatting Native AOT-safe by marking
  Raven-generated structured-display types through Raven.Core instead of
  discovering helper methods with reflection. Explicit `--raven-core`
  references now replace project-evaluated references with the same assembly
  identity, preventing stale or configuration-mismatched Raven.Core assemblies
  from controlling emission. Added a Linux x64 CI smoke test that publishes and
  runs the greenhouse sample and rejects trim-analysis or AOT-analysis warnings.

- Added a reproducible Native AOT path to the greenhouse-monitor sample, with
  host RID detection, native publish-and-run validation, RID-specific artifacts,
  and a documented `linux-arm64` workflow for Linux-based Raspberry Pi devices.

- Added typed `extern const` build inputs with required/default declaration
  forms, invariant type validation, `CompilationOptions` support, repeatable
  `rvnc` and `rvn build --constant NAME=VALUE` providers, `.rvnproj`
  `RavenConstant` items, and command-line-over-project-over-source precedence.
  Successful overrides of source initializers now produce a value-redacted
  informational diagnostic so build-time substitution remains visible.
  The nanoFramework Blinky sample now uses this facility for `LedPin` instead
  of generating Raven source.

- Added a minimal nanoFramework Raspberry Pi Pico-family Blinky sample pinned
  to mutually matching 2.0 preview core and GPIO assembly versions, with a
  generic Raven pin-selection probe, board profiles, reproducible
  Raven-to-`NFMRK2` build and deployment images, dry-run deployment commands,
  an explicit RP2350 firmware-support boundary, and a successful Pico WH
  hardware deployment against the matching nanoCLR 2.0 preview runtime.

- Added a reproducible nanoFramework temperature-monitor MVP sample that
  restores a pinned target reference closure, compiles union- and GPIO-based
  Raven source, and packages it as an `NFMRK2` image.

- Made synthesized union value formatting emit against reduced managed runtime
  surfaces that omit `Type.IsPrimitive` and `string.Replace(string, string)`,
  while preserving full escaping when the target provides the replace API.

- Added standalone `rvnc` options for explicit alternative-runtime reference
  closures: `--no-framework-references` suppresses the host .NET targeting pack,
  while `--target-core-library` adds and selects the target core-library
  identity used during emission.

- Added `EmitOptions.TargetCoreLibraryIdentity`, allowing compiler hosts to
  retarget emitted host core type references to a supplied runtime core-library
  identity without loading target assemblies for execution.

- Stopped the compiler driver from copying the host `System.Private.CoreLib`
  into Raven runtime-dependency closures. This prevents the host core library
  from overriding the target runtime's core library during Native AOT publish.

- Union carriers can now implement interfaces with a conventional base list,
  such as `union Failure: IError`. The compiler exposes the interfaces through
  the symbol API, validates required members, rejects class inheritance, and
  emits CLR interface implementation metadata.

- Attached type macros can now replace a union carrier's interface shape and
  introduce members into the carrier, enabling reusable derived capabilities
  such as error contracts.

- Added the reusable `#[Error]` macro to `Raven.Macros`. It makes a union
  implement `System.IError` and supplies a case-aware `Message` property unless
  the union already declares one. Case-level `#[ErrorMessage(...)]` can now
  provide a Raven string expression with payload interpolation; unannotated
  cases retain the default case-aware message.

- Macro declarations can now bind a union case through an `on` parameter typed
  as `CaseDeclarationSyntax`. Case-level attached-macro replacements are
  contextualized inside union declarations instead of being left detached.

- Union members can match cases from their own declaring union without an
  import or carrier qualifier, including `self is MissingValue` and match arms
  such as `InvalidValue(let value)`.

- Promoted the LINQ-style `query!` DSL from the invocable-macro sample into
  `Raven.Macros`, preserving its expression-fragment completion, hover,
  diagnostics, and `Where`/`Select` expansion behavior.

- Added a Playground example that composes the standard `query!`, `quote!`,
  `#[Error]`, and `#[ErrorMessage]` macros in a runnable WebAssembly program.

- Query macro bodies now classify their DSL keywords and project ordinary
  Raven semantic highlighting through source, predicate, and selector fragments.

- Macro fragment locals with authored declaration spans now project local
  symbols onto their declaring DSL tokens, enabling ordinary hover information
  on declarations such as the `value` in `from value in items`.

- Hovering an invocable or attached macro name now includes documentation from
  the macro implementation alongside its macro kind, targets, arguments, and
  expansion command guidance.

- Hardened macro-reference activation so provider-construction failures report
  the provider type and underlying error through `RAVM001`, remain stable across
  repeated diagnostics, and do not disable macros from healthy references.

- Completed boxing and unboxing conversion classification between value types
  and interfaces they implement. This makes struct union carriers usable
  through their declared interfaces from Raven source, not only in emitted CLR
  metadata.

- Preserved inferred union-case type arguments when reporting a failed
  case-to-carrier conversion, rather than falling back to an open generic
  carrier such as `Result<T, E>`.

- Fixed union-case symbol display so type-use formats omit constructor payloads
  while declaration formats show the inherited case signature without repeating
  the containing union's generic parameters.

- Fixed incremental parsing of edited type members so method signature changes
  retain type-member context instead of being misclassified as file-scoped
  function statements. Category-changing edits still fall back to a full parse.

- Removed the alternate `#Name` invocable-macro syntax. Invocable macros now
  use the single `Name!` carrier for argument lists, raw token bodies, or both;
  `#` remains available for directives and attached macro attributes.

- Generalized invocable macro expansion results around a single `SyntaxNode`,
  with typed expression and statement projections and factories. This removes
  expression-only casts from the execution boundary and prepares centralized
  grammar-position validation without adding multi-node complexity to the MVP.
  A bare raw-body invocation used as a whole statement now requires statement
  syntax, while a parenthesized invocation remains an expression; call-style
  invocations retain normal expression-statement behavior, and category
  mismatches produce a compiler diagnostic instead of reaching the binder.

- Extended the normalized invocable-macro result boundary with explicit,
  immutable member-list output. Empty member lists remain distinguishable from
  no expansion, single-node and list outputs are mutually exclusive, and a
  list returned through an expression or statement carrier is diagnosed rather
  than silently ignored.

- Added a dedicated recoverable `Name!` invocation carrier in type-member
  position while preserving the existing statement envelope at file and
  namespace scope, where semantic macro resolution must decide whether an
  invocation supplies statements or declarations. Qualified macro names and
  raw token bodies now share one parser path, and bare postfix `value!` remains
  nullable suppression.

- Unified expression and type-member `Name!` carriers behind the same
  invocable-macro context surface. Macro authors now use `Syntax`, `Name`,
  `ExclamationToken`, `ArgumentList`, and `TokenTree` consistently instead of
  depending on an expression-only syntax type.

- Added semantic-model expansion for invocable macros in type-member position.
  Expanded documents now splice generated members in order, support explicit
  empty-list removal and single-member results, and diagnose incompatible
  expression or statement output while preserving recoverable source.

- Extended member-producing invocable macros through compiler declaration
  binding and emission. Type-body, namespace, and file-scope invocations can
  now contribute real members; ambiguous file/namespace carriers preserve
  statement behavior until the semantic expansion result selects declarations.

- Completed compact member-producing macro declarations. A
  `SyntaxList<TMember>` return annotation now selects namespace- and type-member
  positions, `expand` normalizes the list into the invocable result, and the
  generated provider preserves those targets through the class-authored ABI.
  Class providers can declare the same positions with `InvocationTargets`.

- Documented the execution, output, input, and tooling boundary between macros
  and source generators: macros transform an explicit authored site inside the
  compiler, while generators add project-wide generated documents through the
  workspace or build host.

- Added normalized macro application metadata that separates attached versus
  invocable application from grammar targets. Macro syntax parameters now expose
  the supplier-oriented `SyntaxInput`, `Context`, and `TokenBody` roles, preserve
  source-backed expression arguments, and rely on ordinary call-site binding to
  infer and validate expanded values.

- Reusable compiler-plugin projects can now place a bare
  `[assembly: RavenCompilerPlugin]` marker and compact `macro` declarations in
  the same source file. Partitioning retains the marker in the emitted plugin
  while lowering only the declarations into provider adapters. Bare-marker
  discovery exports public declarations and provider classes; non-public
  macros remain local to their defining project.

- Simplified Raven-authored macro declarations to `macro Name(...)`, removing
  the redundant `func` keyword. The compiler API now exposes
  `MacroDeclarationSyntax`, `IMacroDeclarationSymbol`, and `SymbolKind.Macro`,
  while semantic tokens classify macro names distinctly for editor clients.

- Simplified Raven-authored macro control flow: `expand` now supplies the final
  expansion and returns from the current execution path, while `replace`,
  `introduce`, editor metadata, and reported diagnostics accumulate until an
  explicit expansion or body fall-through. All macro contexts now expose
  ordinary diagnostic-reporting APIs, and attached macro declarations can request
  a compiler-supplied `AttachedMacroContext` without adding an invocation
  argument.

- Preserved caller-authored syntax reused by invocable macro expansions as
  ordinary visible syntax instead of debugger-hidden generated plumbing.
  Semantic queries now project bound nodes, types, symbols, and contextual
  lambda parameters through that expansion even when the macro has not already
  been bound by another query.

- Added deterministic `MacroContext.CreateUniqueName` allocation for generated
  bindings. It avoids identifiers authored in the invocation document and
  names previously allocated by the same macro context, without conflating
  textual collision avoidance with future call-site/definition-site hygiene.

- Added diagnostic-first `MacroContext.RequireSyntax<TSyntax>` validation for
  macro transformations. Category mismatches now accumulate a source-located
  error and return safely instead of requiring casts or exceptions, including
  exact authored-origin locations for parsed DSL fragments.

- Added cursor-based Raven fragment parsing to macro token streams. Macro
  authors can parse one expression, statement, type, or pattern from the
  current token, receive its recovered syntax and body-relative span, and
  continue reading the outer DSL without precomputing an end span.

- Added invocation-scoped type and symbol inspection helpers for Raven
  expressions parsed by token-tree macros.

- Added cursor-based single-member parsing without weakening exact-whole-region
  member validation.

- Added a parse-result source-provenance overload for mapping generated macro
  syntax back to its authored fragment.

- Added concise structural and factory-form syntax inspection helpers for
  macro authors.

- Macro syntax parse results can now be reported directly through
  `MacroContext.ReportDiagnostics(result)`.

- Added `MacroContext.CreateUniqueIdentifier` for constructing fresh generated
  identifier syntax without repeating name allocation and factory calls.

- Aligned documentation and VS Code grammar highlighting for macro
  declarations, contribution keywords, attributes, target clauses, and
  invocable `Name!` invocations, and made constructor access modifiers and
  union cases with or without payloads consistent.

- Added a standalone Blazor WebAssembly host and GitHub Pages publishing path
  for the experimental component-template showcase, sharing the same Raven
  components, source presentation, styles, and interactions as the Server host.
- Fixed portable-PDB correction when a normalized method maps to an omitted
  trailing `MethodDebugInformation` row, preventing Release compiler bootstrap
  failures in assemblies whose final methods have no debug information.
- Fixed the experimental component-template WebAssembly host startup by
  including the .NET runtime import map and the Raven component assembly's
  explicit runtime dependencies in its published page.

- Added `samples/projects/macro-dsl`, a minimal Raven-authored token DSL that
  demonstrates macro-local keywords, embedded Raven expression regions,
  native fragment diagnostics, expansion, and debugger source provenance in a
  standalone plugin-and-application project.

- Fixed portable-PDB method ownership after assembly-reference normalization.
  Sequence points and local scopes are reconciled against the final PE method
  rows, async and iterator bodies remain attached to their generated
  `MoveNext` methods, and overlapping visible spans within a method are
  suppressed. This restores stable stepping for ordinary, top-level, match,
  async, iterator, and macro-authored executable code.

- Added compiler-owned debugging provenance for executable macro fragments.
  Parsed expressions and statements retain authored `.rvn` locations,
  string-built expansions can provide span mappings, and portable PDBs hide
  unmapped generated plumbing. The VS Code Raven debugger can now build and
  launch a separate .NET startup project, enabling F5 debugging of the Blazor
  template sample through its web host and launch profile.

- Fixed expanded macro documents so generated declarations retain line breaks
  between adjacent members and receive context-aware indentation in compiler
  expanded-source projections, including the VS Code expanded-syntax view.

- Added compiler-owned script submission chains and a dedicated submission
  binder. Variables, functions, and types from earlier submissions now
  participate in semantic binding without being inserted into the current
  top-level lexical scope.

- Script submissions now persist top-level variable values in typed execution
  slots. Later submissions can read and update those values without rerunning
  earlier submission bodies; the storage code path is inactive for ordinary
  files and projects.

- Script submission functions and user-defined types now flow through emitted
  metadata references, allowing later submissions to call and instantiate them
  through normal CLR member references. Submission compilation state and its
  code-generation bridge are isolated behind dedicated internal components.

- Added Raven-owned `RavenScript`, `Script`, `ScriptOptions`, and `ScriptState`
  hosting APIs. Script states execute only the newest submission, retain
  variables and emitted declarations across continuations, and own a
  collectible assembly-loading session that can be released explicitly.

- Script states now expose the typed value of a submission's trailing
  expression through `HasReturnValue` and `ReturnValue`, enabling `eval` and
  interactive hosts without rewriting source text.

- Added `rvn eval <code>` and an MVP `rvn repl`. The REPL retains variables,
  functions, and types across submissions, uses compiler-owned completeness for
  multiline input, and supports `:load`, `:reset`, `:references`, `:help`, and
  `:quit`.

- Centralized top-level function classification and added a semantic-model
  submission declaration projection. Submission functions now bind against
  prior submission state, while PE code generation resolves repeated metadata
  type names against their containing assembly rather than an unrelated cached
  assembly. Normal compilation keeps its existing file-local function policy.

- Added `SyntaxTree.GetSubmissionCompleteness()` for script and interactive
  source. Hosts can distinguish complete submissions, trailing incomplete
  constructs that need more input, and complete submissions with syntax errors.

- Fixed **Raven: Run Active File/Project** in the VS Code extension so an active
  project-backed source runs its owning `.rvnproj`, compiling all project source
  files, while standalone sources continue to run as isolated file applications.

- Fixed nullable generic substitution so Raven's unified nullable symbol is
  preserved independently from its CLR ABI projection. Constructed type
  and method symbols now retain whether the original signature projects to its
  underlying type or `Nullable<T>`, preventing invalid calls such as
  `EventCallback<int>.InvokeAsync` while keeping compiler API nullability intact.
- Metadata symbol loading now falls back safely when an optional dependency is
  absent from a metadata load context instead of crashing type classification.
- Compiler API consumers can query a nullable type's CLR representation through
  `GetNullableAbiProjection()`. The total API distinguishes non-nullable types,
  annotated underlying-type projections, and `System.Nullable<T>` projections
  without exposing Raven's internal nullable symbol implementation.
- Added the off-by-default `EnableIsNotNullNarrowing` compatibility option.
  A direct `value is not null` condition narrows a local or parameter only in
  its true branch, and semantic type information and hover show the contextual
  non-null type there. Raven's canonical `if let` and type-pattern bindings are
  unchanged.

- Raven MSBuild projects now implicitly include `.rvn` source files through the
  standard `Compile` item contract. Set `EnableDefaultCompileItems` to `false`
  and add explicit `Compile` items when a project needs a curated source list.

- Removed the legacy `RavenCompile` MSBuild item. Raven projects now use the
  same `Compile` item contract as SDK-style C# projects, and checked-in Raven
  projects and test fixtures have been migrated accordingly.

- Removed the legacy `Raven.MSBuild.targets` host-project bridge and its
  `RavenProjectFile`/`RavenOutputDir` contract. Raven projects now build as
  ordinary `.rvnproj` projects and participate through `ProjectReference`.

- Removed support for the legacy `.ravenproj` project format from Raven's CLI,
  compiler driver, documentation tool, workspace routing, and VS Code tooling.
  `.rvnproj` is now the sole Raven project-file extension.

- Removed the legacy Raven and composite workspace project-system services.
  `RavenWorkspace`, `rvnc`, and compiler-plugin builds now use the MSBuild
  project-system service directly.

- Migrated project-system, package/framework-reference, generated-source,
  analyzer-option, compiler-output, and file-watcher fixtures to SDK-style
  `.rvnproj` files, and removed obsolete custom-solution persistence coverage.

- Removed the custom `ProjectFile` and `SolutionFile` XML serializers and the
  obsolete file-path solution persistence APIs. Project loading and saving now
  remain entirely on the MSBuild-backed `.rvnproj` path.

- Renamed the Raven.Core sources from legacy `.rav` to `.rvn` and removed its
  explicit `Compile` list. Raven.Core now uses the same implicit source-item
  behavior as other SDK-style Raven projects.

- Documented the remaining MSBuild parity boundary: Raven still needs a
  distributable MSBuild SDK with conventional props/targets, stronger
  design-time and reference-assembly support, and less custom dependency flow.

- Raven's MSBuild compile target now preserves the active `Configuration` and
  inner-build `TargetFramework` when `rvnc` evaluates a project, including its
  project references and compiler plugins. Multi-targeted Release builds no
  longer fall back to Debug or the first declared target framework.

- Raven project evaluation now ignores the SDK-injected
  `Microsoft.NETCore.App` framework item. The workspace already supplies the
  target framework reference assemblies, so package-only projects no longer
  trigger a redundant restore.

- MSBuild-backed `.rvnproj` workspace evaluation now applies `.editorconfig`
  diagnostic severity and suppression settings to compilation options.

- Fixed Raven MSBuild incrementality so unchanged projects skip `CoreCompile`.
  Logical package and framework-reference names are no longer treated as input
  file paths; their resolved assemblies remain tracked through `ReferencePath`.

- `dotnet clean` now removes Raven-owned generated sources, intermediate and
  copied documentation trees, dependency manifests, and runtime dependency
  artifacts from the active build configuration and target framework.

- Added optional target types to macro expression fragments through
  `CreateExpressionFragmentRegion`. Macro DSLs can now give authored inline
  lambdas normal parameter inference and hover without exposing private DSL
  trees. Optional provider failures remain isolated, and visible-value lookup
  now handles detached recovered fragment syntax without crashing hover.

- Fixed `TextSpan` value equality metadata so Raven code can use `==` and `!=`
  without introducing an unsupported nullable conversion during emission.

- Extended the HTML-to-Blazor macro prototype so component parameters of type
  `EventCallback` or `EventCallback<T>` accept either callback references or
  inline Raven lambdas. The macro now target-types the authored expression as
  `Action` or `Action<T>` and emits the matching `EventCallback.Factory.Create`
  wrapper, removing that boilerplate from component code.

- Extended macro token symbol projection to contextual DSL references. The
  HTML-to-Blazor sample now resolves component attributes to their ordinary
  component property symbols, enabling standard hover and go-to-definition
  without exposing the macro's private parser representation. Token lookup
  follows reported Raven fragments into nested macro invocations, explicit
  DSL token associations take precedence over containing fragments, and macro
  invocation hints no longer occupy unresolved text inside token-tree bodies.

- Updated the HTML-to-Blazor sample so component parameters and matching DSL
  attributes follow .NET PascalCase naming conventions.

- Extended the HTML-to-Blazor sample with an ordinary Razor `StatusBadge`
  component from a referenced Blazor project. The HTML macro now also accepts
  qualified component tags and maps their terminal type token and parameters
  to ordinary compiler symbols for editor tooling. The badge's co-located
  `.razor.css` demonstrates that components instantiated from Raven templates
  retain Blazor's normal CSS-isolation pipeline.

- Added evaluated `MacroOption` project items as a general immutable build-to-
  macro configuration channel. The HTML-to-Blazor sample now uses it with the
  Static Web Assets SDK to rewrite, bundle, publish, and apply isolated
  `Counter.rvn.css` without generating Razor files or implementing a CSS parser.

- Fixed workspace loading for compiler-plugin project references so the built
  plugin assembly is available as both a macro provider and an ordinary
  metadata reference. Macro libraries can now expose runtime helper types used
  by their expansions without producing false editor diagnostics.

- Fixed macro-fragment semantic queries over collection comprehensions and
  nested macro expansions so detached fragment syntax no longer crashes while
  creating synthesized locals, lambdas, or parameters. Hover now resolves the
  outer comprehension source, condition, and iteration-local members. Nested
  token-tree macro fragments inherit the lexical scope at their invocation, so
  HTML expressions inside a comprehension resolve the item, its members, and
  caller callbacks without HTML-specific language-server logic. Hover uses
  authored names for compiler-synthesized comprehension locals and avoids
  presenting a nested macro's generated lambda as the authored DSL symbol.

- Added optional ordinary-symbol targets to macro token metadata. Outer DSL
  tokens now reuse normal VS Code hover and go-to-definition, with the HTML
  sample resolving component tags such as `<Greeting>` without exposing its
  private parser structure or adding HTML-specific language-server code.

- Added compiler-owned semantic lookup and normal VS Code hover and
  go-to-definition presentation
  for ordinary Raven expression and statement fragments inside token-tree
  macro DSLs. Hover resolves caller locals, macro-introduced typed locals, and
  their members through the same span metadata used by completion. Optional
  declaration spans let DSL-introduced locals navigate back to their authored
  token, without an HTML- or query-specific editor integration.

- Added `fragment` and `token` contributions to token-tree `macro`
  declarations, so Raven-authored DSL macros can publish ordinary Raven
  expression, statement, type, pattern, or member regions, typed locals, and
  token kind/classification metadata without separate provider classes.
  Dedicated providers remain supported when tooling must be independent from
  full expansion.

- Extended the isolated HTML-to-Blazor macro sample with expression-based
  conditional content, canonical prefix match rendering, filtered
  list-comprehension rendering, native Blazor keys, and interactive
  Match and Todo showcases whose model changes re-evaluate the rendered
  expressions. The Match showcase now renders and destructures payload-bearing
  union cases instead of matching integer phases.

- Fixed collection-comprehension iteration locals captured by nested lambdas
  so each generated delegate snapshots the current iteration value instead of
  reading an uninitialized shared closure field.

- Added end-to-end DSL-tooling acceptance coverage that compiles the checked-in
  HTML macro and verifies cached token/fragment snapshots, cursor routing, and
  authored diagnostics. The HTML/Blazor showcase now highlights its Raven code
  and relies on inferred `unit` return types for effect-only functions.

- Added `MacroInputSnapshot` as the compiler-owned combined view of a
  token-tree invocation's classified tokens and embedded Raven regions, with
  deterministic source ordering and most-specific cursor lookup. The language
  server consumes this combined view for macro semantic highlighting.

- Added compiler-owned macro token snapshots with provider raw kinds, authored
  spans, stable standard or provider-defined kind names, keyword overlays, and
  optional lightweight token classifications.
  Invalid or failing optional metadata is normalized per token rather than
  discarding otherwise valid snapshot data.
  Token providers remain independent of Raven's global `SyntaxKind` values.
  Token and embedded-fragment tooling results are cached by the owning semantic
  model for the immutable invocation snapshot.
  The language server now projects available macro token classifications into
  semantic highlighting without loading or invoking providers itself.
  The HTML-to-Blazor prototype supplies lightweight body-token classifications
  in addition to its embedded Raven expression regions.

- Added an optional token-tree macro fragment-region provider and compiler API
  for surfacing body-relative expression, statement, type, pattern, and member
  spans as authored source regions without exposing a macro's private DSL tree.
  The HTML-to-Blazor sample now publishes its embedded Raven expression spans
  through that contract. Ordinary Raven completion now routes through reported
  regions using the invocation's caller scope, including local-symbol and
  member-access completion, without requiring a DSL-specific completion API.
  The Raven-authored LINQ-like query sample now proves the same contract for
  its source, predicate, and projection fragments. Fragment regions can also
  carry compiler-owned locals, with a focused sequence-element helper allowing
  the query DSL's range variable to receive typed member completion in its
  predicate and projection without exposing generated lambdas. Schema-backed
  DSLs can provide an explicitly typed local directly.

- Added exact-one member-declaration parsing for standalone syntax construction
  and token-tree macro bodies. Empty, multiple, import-only, and global-
  statement inputs are rejected instead of silently selecting a declaration.

- Added source-backed type, pattern, and compilation-unit parsing to token-tree
  macro contexts, with diagnostic-bearing results mapped to authored body
  locations, plus matching `SyntaxFactory` entry points for standalone text.
  Recovered macro fragment syntax now also retains its authored source
  position instead of being rooted at position zero.

- Fixed empty collection expressions targeting `ImmutableArray<T>` crashing
  emission when the selected zero-argument static factory is metadata-marked
  as an extension method.

- Fixed bare type patterns such as `value is BaseType` being bound as value
  constants and emitting invalid equality calls.

- Fixed `rvnc` runtime dependency copying for `Microsoft.NETCore.App.Ref` and
  `Microsoft.AspNetCore.App.Ref` inputs so executable projects copy runtime
  assemblies instead of unloadable reference assemblies.

- Restricted authored union bodies to cases, computed properties, indexers,
  ordinary methods, and computed static properties. Storage properties and
  other member kinds now report diagnostics, keeping union representation and
  construction compiler-controlled in line with the C# union model.

- Changed the body-declared union case ABI to emit non-generic cases inside the
  union and generic-union cases inside an explicitly annotated non-generic
  companion. Raven merges the carrier and companion during metadata import, so
  case lookup, `import Union.*`, preludes, matching, and semantic ownership stay
  unchanged while each CLR case carries only the generic parameters it uses.
  The carrier retains the C# union constructor, `Value`, and `TryGetValue`
  surface, and C# can construct and match cases as `Result.Ok<T>` and
  `Result.Error<E>`.

- Raven.Core nullable conversions and JSON naming-policy handling now use
  explicit typed pattern bindings, and `Option` construction is qualified to
  remain unambiguous against .NET 11 framework metadata.
- Union cases now support positional unnamed payloads such as
  `case Some(T)` and `case Pair(int, string)`. They project public `Value` or
  `Item1`/`Item2` properties and stable generated constructor parameter names
  for .NET interop, while normal Raven symbol display keeps the names omitted.
  Named and unnamed payload forms cannot be mixed within one case. Raven.Core's
  `Option.Some`, `Result.Ok`, and `Result.Error` now use the positional form.
- Stabilized pre-nested union case construction and emission. Imported
  free-standing cases retain contextual carrier conversion in constructor
  arguments, explicit case-typed expressions emit the case value itself,
  nullable value payloads emit valid `Nullable<T>` values, and carrier display
  preserves the carrier's complete generic type arguments.
- Canonicalized framework collection contracts loaded through runtime and
  facade assemblies so Raven Core extensions bind consistently in mixed
  reference environments such as the browser playground.
- Fixed generic method inference so method-group adaptation cannot widen a type
  argument already inferred from an ordinary argument.
- Fixed bound-tree traversal through assignment expressions so async capture
  analysis preserves locals used across suspension, including await-for
  enumerators.
- Fixed closure emission for target-typed lambdas inside Result-propagating
  namespace functions when replayed binding omitted an outer parameter from the
  recorded capture set.
- **Breaking:** Raven no longer performs nullable-specific control-flow
  refinement. A value with static type `T?` remains nullable after direct null
  checks and must be explicitly pattern-bound, converted, conditionally
  accessed, or suppressed before dereference. `TypeInfo` no longer exposes a
  separate null-flow result, `CompilationOptions.EnableNullFlowAnalysis` has
  been removed, and `RAV0402` now reports a static nullable-value access.
  Nullable metadata remains part of source/PE boundary projection; in
  particular, `MaybeNull` return contracts produce statically nullable results.
- Parenthesized expressions now pass their contextual target type to the
  enclosed value, keeping target-bound union cases stable after cold queries.
- Cold contextual semantic queries now seed preceding lexical declarations
  before binding their statement. Lambda parameters resolve against their
  contextual delegate instead of falling through to a later shadowing local.
- Parenthesized simple lambdas such as `(value => value)` are now parsed as
  parenthesized expressions, while `(value) => value` remains the distinct
  parenthesized-parameter lambda form.
- Target typing now reaches only the value-producing branches of nested `if`
  expressions and the trailing value of block expressions. Generic union cases
  in nested match arms retain their constructed carrier type without restoring
  ambient target-type leakage into unrelated descendants.
- Missing closing parentheses in function and method parameter lists now
  recover at return annotations, constraint clauses, and body boundaries.
  Later declarations remain independently parseable and bindable during edits.
- Binder target-type scopes are now attached to the expression they target
  instead of flowing ambiently into every descendant. Composite operands keep
  their own semantics, while genuinely target-dependent forms such as enum
  member bindings receive their context explicitly.
- Constructed nested generic members now canonicalize substituted self-types
  back to their current constructed receiver. Source and PE conversion
  operators consequently preserve both outer and inner type arguments in their
  containing and return types.
- Binary-expression result targets no longer flow into their operands. A
  Boolean context such as a catch filter therefore preserves the method return
  target of a nested `return` expression instead of coercing its value to
  Boolean before operator binding.
- Catch filters now participate in public reachability analysis as required
  expressions. Nested `return` expressions make the catch body unreachable
  without re-entering method binding during diagnostic production.
- Public control-flow analysis now recognizes abrupt expressions in required
  conditions, loop inputs, lock receivers, and match scrutinees. A nested
  `return` makes dependent branches and following statements unreachable in
  either semantic-query order.
- Postfix null suppression now has an explicit bound-tree identity and produces
  a non-nullable expression type. Inferred locals no longer
  retain the nullable operand type or report a false possible-null dereference.
- Reachability analysis now recognizes nested `return` expressions inside
  eagerly evaluated invocation arguments, unary operands, receivers, indexers,
  assignments, and object construction. Following statements are marked
  unreachable, and public control-flow results include the nested return node.
- User-defined conversion classification now selects an exact source or target
  operator independently of declaration and semantic-query order instead of
  returning the first applicable member. Competing candidates are compared on
  both standard-conversion legs, while exact implicit operators retain a fast
  path for reference-heavy builds.
- Raven-emitted generic interfaces now preserve `in` and `out` variance in
  their CLR generic-parameter metadata. Reloaded PE symbols consequently apply
  the same covariant and contravariant interface conversions as source symbols.
- Imported type-resolution scopes are deduplicated by compiler scope identity
  instead of recursively comparing complete symbol graphs. This removes
  pathological symbol-comparison work from reference-heavy Raven builds while
  retaining each distinct source and metadata scope.
- Constructed generic properties, indexers, and events now project accessors
  back to the constructed member, and substituted parameters are owned by their
  constructed method rather than directly by the containing type. Raven source
  and emitted PE symbols now agree across the complete member graph.
- Metadata `[MaybeNull]` output contracts now project call results as statically
  nullable Raven types when the underlying type can represent null.
- Generic inference and constructed signatures now preserve type parameters
  nested through nullable arrays, tuples, and constructed generic arguments.
  Raven tuple projections compare consistently with emitted
  `System.ValueTuple` signatures, and incomplete available-state inference
  falls back to authoritative binding instead of dropping a generic overload.
  Mixed suffixes such as `T?[]`, `T[]?`, and `T?[]?` also retain their written
  nesting order in the syntax tree.
- Raven-emitted generic type and method parameters now preserve `notnull` when
  reloaded from metadata. Constraint round-trip coverage also locks `class`,
  `struct`, `new()`, base-class, and interface constraints across source and PE
  symbols.
- Nested constructed generic types now substitute outer type arguments inside
  their own parameter constraints for both source and metadata symbols.
  Constructor binding validates the final constructed type, so dependent
  constraints cannot be bypassed by using a generic nested type as a call
  target.
- Nullable match exhaustiveness now preserves the complete non-null pattern
  domain instead of reducing it to one opaque underlying-type case. Booleans,
  enums, and sealed hierarchies can be covered case by case alongside `null`;
  open hierarchies still require a base-type or `_` fallback. Missing-case code
  fixes now generate typed sealed-hierarchy bindings from nullable scrutinees.
- Nullability documentation now defines one coherent Raven policy: unified
  nullable symbols for reference and value types, strict flow-based proof of
  safe access, pattern-first handling, `Option<T>` for domain absence, and
  direct null checks as supported compatibility forms. Compiler and analyzer
  configuration are documented as policy controls rather than alternate type
  systems.
- Generic inference for `ref`, `out`, and `in` arguments now consumes the
  referenced element type instead of leaking compiler-only address/ref wrapper
  symbols into constructed method type arguments. Exact by-reference kind and
  addressability checks still run during overload applicability.
- Semantic queries after an event- or property-accessor body edit now recover
  the accessor's method binder directly, preserving accessor parameters and
  edited local types without forcing complete source declaration binding.
- Generic calls rejected by type-parameter constraints now retain the inferred,
  constructed method as their semantic candidate. Nullable generic parameters
  are projected consistently through Raven's unified nullable symbol model for
  both source and metadata methods.
- Control-flow analysis now lets an abrupt `finally` replace pending loop
  transfers before publishing exits. A `continue` in `finally` therefore
  suppresses an enclosed `break` instead of making a non-completing loop appear
  to have a reachable endpoint.
- Lazy source member declaration now preserves every constructed containing-type
  layer when rebuilding nested receivers. Rejected generic overload candidates
  consequently expose the same projected constraints and containing types as
  their metadata equivalents.
- Public type information for constructor invocations now reports the
  constructed containing type instead of the constructor's `unit` return type,
  including every construction layer of nested generic types.
- Constructing an error type through the public named-type API now preserves the
  same recovery symbol instead of throwing `NotSupportedException`, keeping
  semantic tooling total while source is incomplete. Error types also identify
  themselves as closed type definitions through the ordinary symbol contract.
- Local functions declared in nested statement and expression blocks no longer
  leak into enclosing scopes through their emitted container. Lexical function
  overload sets are restored on block exit, and semantic lookup admits local
  functions only through an enclosing block.
- An incomplete generic constraint clause such as `where T:` now reports a
  localized missing-constraint diagnostic while retaining the declaration and
  later sibling declarations for semantic queries during edits.
- Constant-false catch filters likewise exclude their unreachable catch-body
  mutations from the null-state joined after a `try` statement.
- Cold public symbol queries now apply a method group's contextual delegate
  conversion instead of returning an unresolved candidate set. Imported
  generic and non-generic namespace-function overloads therefore select the
  same method before and after diagnostics are collected.
- Lexical function scopes now retain complete overload sets instead of replacing
  an earlier overload with the last declaration of the same name. Higher-order
  generic calls therefore see generic and non-generic namespace-function
  overloads consistently, independent of declaration and semantic-query order.
- Semantic queries over object-initializer syntax no longer throw during edit
  recovery. Attached initializers report their containing construction type,
  while temporarily detached recovery nodes produce an error result.
- Conditional access now uses an expression-local non-null receiver conversion,
  preventing false nullable-input diagnostics when invoking source extension
  methods through `?.` without refining the original storage.
- Reuse unchanged local macro partitions even when they contain authored
  diagnostics, remapping those diagnostics after consumer-only workspace edits
  instead of recompiling the macro partition.

- Overload resolution now prefers an exact non-generic method over a generic
  candidate whose inferred construction produces the same parameter sequence,
  independent of declaration order. The same rule selects methods when a method
  group is converted to a delegate.
- Raven.Core's union JSON converters now preserve nullable payloads through
  reflection by carrying the declared case/member type separately from the
  possibly null value. Their Raven signatures also match the nullable .NET
  contracts used by `JsonSerializer` and reflection invocation.
- By-reference overload applicability now follows CLR signature identity for
  nullability: nullable reference annotations do not make an otherwise matching
  `ref`, `out`, or `in` argument inapplicable, while nullable value types remain
  distinct.
- Generic method inference now widens repeated type-parameter bounds for a
  base/derived argument pair instead of depending on argument order. Partial
  explicit type arguments on namespace functions also remain open through
  invocation binding, so trailing fixed arguments and leading inferred
  arguments are combined by the shared overload resolver.
- Invocation and property-assignment inputs now honor .NET nullability
  contracts. Non-nullable and `DisallowNull` inputs reject null or nullable
  values, `AllowNull` accepts them without changing the declared/read type, and
  PE property attributes are available through the public symbol model.
- Source named types now expose the same local CLI `MetadataName` as PE named
  types, including generic arity but excluding namespace and containing-type
  paths. `ToFullyQualifiedMetadataName` owns complete identities, and emission
  now uses it explicitly for top-level types while retaining nested builders.
- PE by-reference parameters now retain their nullable element annotation,
  using write-state nullability for `out` parameters even when reflection
  exposes the annotation on the root by-ref node.
- Constrained generic overloads now participate in fast semantic-query ranking
  only when their constraints are satisfied. A generic identity conversion can
  beat an `object` fallback, while a rejected generic candidate leaves the
  fallback selectable, independent of declaration and diagnostic query order.
- Fast semantic-model queries now apply generic method constraints before
  publishing an invocation target. Dependent constraints such as
  `TDerived: TBase` work for explicit and inferred calls through emitted Raven
  libraries; invalid calls expose a failed candidate instead of a selected
  method.
- Name-based PE member lookup now resolves nested generic types by their
  Raven-facing name (for example, `Inner` as well as the CLI name `Inner`1`).
  Constructed nested generic types and their methods retain equal source/PE
  identity across emit and reload, including inherited containing-type
  substitutions.
- `ConstructedMethodSymbol` object equality and hashing now use its constructed
  signature identity instead of proxying to the open method definition.
  Reflexive and independently reconstructed methods behave consistently in
  ordinary sets as well as with `SymbolEqualityComparer`.
- Source and PE symbols now retain stable identity across an emit/reload generic
  boundary. PE modules expose their scope name and containing assembly when
  reflection omits a module file name, and source generic method
  `MetadataName` follows the CLI name rather than documentation-ID
  double-backtick notation.
- Definite-assignment analysis for `out` parameters now joins the actual exits
  from `loop` statements. Assigning before every reachable `break` satisfies
  the contract, while any unassigned break path still reports `RAV0269`.
- Removed the unused placeholder local table and throwing declaration path from
  `LocalScopeBinder`. Lexical locals remain owned by `BlockBinder`, leaving the
  local-scope binder as the forwarding semantic boundary it actually provides.
- `IForLoopOperation` now exposes source `for let` patterns and no longer
  reports the binder's synthetic iteration temporary as the loop local.
  `while let` and pattern-based `for` loops are covered as first-class public
  operation shapes.
- PE method and parameter symbols now project nullable flow attributes from
  referenced assemblies, including return-level `MaybeNull` and parameter-level
  `NotNullWhen` constructor values. The metadata decoder is shared across
  method, return, and parameter attributes.
- Higher-order generic calls now preserve constraint failures discovered while
  constructing a method-group argument. Passing a constrained generic function
  with incompatible inferred type arguments reports the constraint violation
  instead of silently accepting the invocation.
- Symbol queries for method-group arguments now use the enclosing invocation's
  contextual binding before falling back to the visible open declaration. This
  keeps inferred method symbols stable across cold queries, diagnostic queries,
  and workspace edits.
- Constraint clauses that name undeclared type parameters now report `RAV0360`
  for functions, methods, function expressions, and macro declarations instead of
  being silently ignored.
- Duplicate lexical bindings in the same scope now report `RAV0167` as binding
  errors. `RAV0168` remains a warning for intentional or accidental shadowing
  across nested scopes.
- Unsupported or programmatically constructed literal syntax now produces an
  invalid-expression diagnostic and bound error expression instead of throwing
  from semantic binding.
- Incomplete interpolated strings remain bindable as strings during edits, and
  unknown constructed content recovers through an invalid-expression
  diagnostic instead of an exception.
- Removed the obsolete `TypeUnionSymbol`, `ITypeUnionSymbol`, and
  `TypeKind.TypeUnion` compiler API and all associated conversion, inference,
  exhaustiveness, emission, analyzer, and language-service behavior. Raven's
  union feature remains independent; union syntax no longer falls back to a
  synthesized or common-base type when its required union definition is absent.
- `GetTypeInfo` now reports contextual conversions consistently for return,
  assignment, and argument expressions. In particular, explicit return values
  converted to a standard-union carrier retain their natural type while
  exposing the carrier as `ConvertedType`, independent of expression shape,
  available-state path, and query order.
- Bound-tree walkers now use generated expression and statement dispatch and
  accept every bound-node family without throwing on non-block statements.
  This prevents analysis and lowering walkers from silently skipping newly
  introduced bound expressions.
- Pattern binding now recovers from unsupported synthetic pattern kinds with a
  normal invalid-term diagnostic and error pattern instead of throwing. This
  keeps semantic APIs total for edited or programmatically constructed trees.
- Constant evaluation now folds logical negation of Boolean constants, so
  control-flow and missing-return analysis recognize loops such as
  `while !false` as non-terminating unless a reachable break exists. Boolean
  conjunction, disjunction, and same-type constant equality are folded as well.
- Control-flow analysis now recognizes parenthesized, converted, and
  all-abrupt `if` and `match` expressions as non-completing, including when
  such an expression is nested in a local initializer.
- Nullable type symbols now project the underlying type's declared members for
  both reference and value types. Public `GetMembers` therefore agrees with
  `LookupType` and `IsMemberDefined` instead of exposing only base-type members.
- Nullable symbol APIs now distinguish structural inspection from total
  normalization: `TryGetNullableUnderlyingType` exposes nullable wrapping,
  `GetNonNullableType` replaces the ambiguous `GetPlainType`/`StripNullable`
  helpers, and `GetNullableType` provides an immutable, idempotent nullable-type
  transform. The resulting type symbol is the semantic nullability result for
  both reference and value types; there is no parallel nullable-annotation API.
- Lowering macro-introduced methods now preserves the binder-owned source method
  when generated syntax is contextualized into an authored semantic model.
  Emission no longer re-queries a detached declaration through a semantic model
  that owns a different syntax tree.
- Metadata loading now preserves non-null owner and type contracts for PE field,
  property, event, and method symbols, using the compiler error type for
  unreadable referenced signatures. Non-constant PE fields now return no
  constant instead of invoking an invalid reflection operation, and projected
  tuple fields no longer inherit from PE symbols with absent reflection state.
  Syntax trees always expose source text; detached syntax nodes and tokens
  explicitly expose nullable parents and source behavior, while default tokens,
  node-or-token values, syntax lists, and separated lists are safe to inspect.
  Child-list and reflected-property projections now materialize stable cached
  views, detached nodes are rejected as declaration-table keys, and nested PE
  types preserve their declaring type, namespace, and module ownership.
  Separated-list tokens retain their actual parent and source position, while
  token replacement can safely descend into structured recovery trivia.
  Constructed generic methods preserve substituted array metadata, and
  synthesized entry points use the compilation's canonical `string[]` type.
  Detached symbols now expose nullable assembly and module containment in line
  with the public compiler API while retaining stable names for presentation.
  PE array loading preserves pointer and by-reference element symbol kinds
  instead of projecting every wrapper element as a named type.
- Public compiler-model queries no longer throw for array, tuple,
  and module namespace symbols. `SourceText` now provides cached line
  collections with line-break spans, validated copy operations, and cancellable
  full or span-based writes without creating substring values.
- Tuple symbols now report tuple identity consistently across source,
  metadata, constructed, and aliased symbols. `UnderlyingTupleType` is present
  only for tuple projections and is explicitly nullable for ordinary named
  types.
- Semantic-model queries now reject foreign and detached syntax consistently,
  including symbol, type, operation, capture, flow-analysis, function-parameter,
  and macro-expansion queries. Semantic-model acquisition distinguishes a null
  tree from a non-null tree that is not part of the compilation, and reversed
  statement regions no longer produce a successful control-flow analysis.
- Source fields model an absent or null constant value without violating their
  symbol contract. Failed type-resolution results without a detailed issue now
  produce the ordinary fallback diagnostic instead of throwing, and parser
  recovery coverage now checks every incomplete prefix of a macro declaration with
  a match body.
- Async lambda return-target and iterator signature recognition no longer
  assumes that every named type exposes an original definition or a complete
  namespace-parent chain, preventing malformed or custom symbols from causing
  binding failures.
- Nullable metadata now uses the .NET transform-flag convention for nested
  generic arguments, arrays, generic value types, and by-reference positions.
  Raven also imports both uniform and positional nullable annotations without
  changing overload applicability based only on reference-type annotations.
  Emitted source types now carry the conventional non-null nullable context, so
  unannotated reference signatures round-trip as non-null through both .NET
  reflection and Raven metadata import without redundant position attributes.
  Synthesized nullable context and constraint attributes are emitted from raw
  metadata blobs, avoiding unsupported constructor introspection when compiling
  in the WebAssembly Playground.
- Expression blocks now project `return` and `throw` items as abrupt expression
  statements; bare expression-form `return` carries implicit `unit`. `break`
  and `continue` remain statement-only and consistently report `RAV1902` or
  `RAV1903` from expression blocks, including macro bodies and blocks nested in
  loops.
- Control-flow analysis now models unconditional `loop` statements, reachable
  `break` exits, literal-true `while` loops, `unsafe` blocks, and `finally`
  execution consistently. Exhaustive match statements now make their endpoint
  unreachable when every arm returns or throws; missing coverage, guards, and
  completing arms remain reachable.
- `out`-parameter definite assignment now joins exhaustive match arms and
  respects proven non-terminating loops. Raven locals continue to require an
  initializer at declaration; the unused `RAV0165` use-before-assignment
  descriptor has been removed instead of advertising an inactive rule.
  Missing-return, unreachable-code, and `let ... else` diagnostics no longer
  disappear behind blanket exception suppression when a body contains an
  independent binding error.
- Function declarations now have explicit isolation coverage proving that body
  errors retain the declared signature, stay confined to the broken
  declaration, and do not prevent valid sibling resolution after workspace
  edits. `if` expression binding no longer changes scope by silently falling
  back to the enclosing binder when branch-binder construction fails.
- Target-typed expression binding now keys semantic cache entries by target type
  for every expression form, including wrappers such as parenthesized
  expressions, instead of relying on a syntax-kind allowlist. Semantic results
  are stable regardless of which target-type context binds the syntax first.
- Open generic method groups now infer and construct candidates from target
  delegate parameter types. Their constructed signatures participate in outer
  generic inference, delegate conversion, and semantic symbol publication, so
  calls such as `Apply(21, Identity)` resolve both methods consistently.
- Nullable parameter types now retain their underlying type during namespace
  function signature declaration. Distinct overloads such as `string?` and
  `object?` are no longer misdiagnosed as duplicates, while null-literal calls
  consistently select the more specific reference overload.
- Ambiguous invocations now publish `CandidateReason.Ambiguous` and the complete
  candidate set through `SemanticModel.GetSymbolInfo`. Opportunistic invocation
  lookup falls back to authoritative binding when it cannot select a method.
- Failed invocation binding now retains every considered method candidate, so
  `GetSymbolInfo` exposes useful candidates with
  `CandidateReason.OverloadResolutionFailure`.
- Incremental match exhaustiveness now has add-and-restore coverage for source
  enums, Raven union cases, and sealed-hierarchy permitted subtypes, including
  agreement between diagnostics and `GetMatchExhaustiveness` across snapshots.
- Incomplete constructor declarations now recover with a missing block and a
  targeted `RAV1028` diagnostic instead of throwing or silently accepting a
  bodyless `init`. Recovery preserves following type members, and parser
  mutation coverage now includes contemporary constructor and macro syntax.
  Type-only declaration patterns now use their optional designation directly
  instead of manufacturing a designation containing `None` tokens.
- Incremental syntax updates now retain fragment parser diagnostics, discard
  stale diagnostics from replaced syntax, and shift unaffected diagnostic spans
  after edits. Green-node replacement also preserves unchanged sibling
  identities instead of rebuilding the entire tree. Incremental parser tests
  compare exact syntax shape and diagnostics with an authoritative full parse,
  including incomplete macro declarations and repair edits. Recovery-sensitive
  edits now fall back to an authoritative full-document parse, record and log a
  reason-coded event for stabilization, and support a strict test mode that
  throws rather than hiding an unexpected fallback.
- Raven's nullability and control-flow code actions are usable through the
  language server again: structured diagnostic arguments now survive the LSP
  round trip, null-identity guidance is registered by default, nullable-to-Option
  rewrites generate canonical `let` bindings, and if/else-to-match refactorings
  preserve exact fallback semantics with `_` instead of guessing complementary
  cases from names. The VS Code lifecycle log now records code-action requests
  and returned action counts for future editor-side diagnosis.
- Match exhaustiveness quick fixes now add all missing arms in one
  deduplicated action for match statements and expressions, including matches
  authored inside macro declarations. Generated patterns follow the scrutinee:
  typed bindings for sealed classes and parenthesized unions, positional
  bindings for sealed records, target-typed cases for case-declared unions and
  enums, and literal patterns for finite literal cases.
- Macro bodies now participate in primary semantic diagnostics like
  ordinary function bodies. Invalid local macros report against authored source
  immediately instead of waiting for the projected macro assembly, and project
  diagnostics no longer replace those errors with generated source positions.
  A broken macro declaration no longer prevents valid sibling macros from compiling
  and expanding, and attached macro targets are modeled as implicit parameters
  for normal lookup and semantic tooling. Incremental recovery now preserves
  incomplete macro bodies, while language-service analysis retains the complete
  authored macro compilation even when emission filters out a broken macro.
  Document-scoped compiler diagnostics now unify the consumer and macro
  projections of an authored file, so VS Code publishes macro-body diagnostics
  during edits. Invocations still resolve to a recognized local macro
  declaration when its implementation is broken, avoiding misleading
  unresolved-macro cascades, while hover remains available throughout macro
  parameters and bodies.
- RavenDoc now omits redundant `public` modifiers, hides compiler-emitted
  extension grouping types and implementation-only accessors, preserves
  protected accessor contracts, and renders operator signatures without a
  duplicated `func` keyword.
- RavenDoc now groups case-declared union cases under their declaring union
  using logical Raven names and signatures, while keeping parenthesized
  member-type unions distinct and suppressing separate emitted case-type pages.
- Published Raven.Core API pages are now generated from the Raven project
  rather than its metadata assembly, restoring GitHub source links with line
  anchors. Workspace project loading also honors `RavenEmitCoreTypesOnly` by
  disabling framework projections while Raven.Core itself is analyzed.
- Abstract syntax API families now carry generator-owned closed-hierarchy
  metadata. Raven imports permitted subtype lists from referenced assemblies,
  so matches over the `SyntaxNode` root, structured trivia, expressions,
  statements, patterns, names, types, members, and other intermediate syntax
  categories receive ordinary exhaustiveness diagnostics and missing-case
  feedback, including recovery-only syntax nodes.

- Unit-returning callables now report `RAV9034` when their final expression
  produces a non-unit value, including effectful invocations. This prevents a
  discarded value from looking like a valid tail result; `_ = expression`
  remains the explicit intentional-discard form. The analyzer diagnostic can
  be disabled through standard `.editorconfig` severity configuration.
  Consumed block-expression and value-returning lambda tails remain valid
  implicit results and are not reported.
- Consolidated full returned-value handling into `RAV9034`, removing the
  overlapping `RAV9029` diagnostic. Value-forming outer expressions such as
  `2 + Compute()` are now reported even when a nested call may have effects,
  while full mode extends the same diagnostic to bare calls and member access.
- Added a user-facing built-in analyzer reference with default severities and
  `.editorconfig` override guidance to the main documentation navigation.
- Added a Playground sample demonstrating Raven's support for functional
  programming patterns within its pragmatic, general-purpose model: immutable
  transformations, value-producing `match` and `if` expressions, block
  expressions, final-expression returns, and an effectful output shell around
  a pure calculation core.
- RavenDoc now accepts repeatable `--value name=value` inputs and substitutes
  explicit `{{name}}` placeholders in Markdown, enabling publishing workflows
  to inject paths, versions, commit identifiers, and version stamps while
  leaving unresolved placeholders visible.
- RavenDoc now separates its reusable page template and static assets from
  symbol extraction, renders compact API headings, editor-like signatures with
  generic constraints, distinct namespace/member icons, structured
  documentation sections, and a responsive page outline.
- Updated tests, samples, and language-facing documentation to use canonical
  `let` lexical bindings while retaining `val` for immutable properties and
  compatibility coverage. Compiler API, analyzer, source-generator, and macro
  examples now prefer Raven where the API is being consumed from Raven, and
  contributor guidance defines a gradual Raven-first infrastructure and
  bootstrap boundary.
- Added `Raven.Macros.Sha256Digest!` with the imported `sha256Digest!` alias.
  It hashes literal values during compilation and expands to a lowercase
  hexadecimal string, avoiding runtime hashing and naming collisions with
  .NET's `SHA256` type.
- Added `Raven.Macros.EmbedFileContent!` with the imported
  `embedFileContent!` alias. It resolves paths relative to the invoking source
  file, embeds UTF-8 text as a string literal, diagnoses missing files, and
  invalidates cached expansions when observed files change or disappear.
- Macro declarations now appear in VS Code's document outline with a
  distinct operator symbol, including local functions nested in their bodies.
- The documentation build now publishes independent RavenDoc API sites for
  `Raven.Core` and `Raven.Macros` alongside the DocFX language site and browser
  Playground. Library documentation is prominent in the main navigation,
  compiler APIs are supporting tooling reference, and macro pages link to the
  compiler syntax-tree guide.
- RavenDoc now renders namespace functions and `macro` declarations on
  namespace pages. Namespace-function pages preserve the Raven-facing shape
  while identifying the emitted CLR container for consumers in other .NET
  languages.
- Moved the standard `quote` and `compile` declarations into the Raven-authored
  `Raven.Macros` compiler-plugin assembly. Its aliases require
  `import Raven.Macros.*`, while canonical qualified names remain available.
- Raven compiler-plugin projects marked with `RavenCompilerPlugin` can now emit
  reusable `macro` declarations, and compiler/MSBuild runtime dependency
  propagation follows actual emitted assembly references instead of scanning
  source for specific macro names.
- Fixed a language-server hover regression that could recursively materialize
  metadata symbols while resolving qualified names. Metadata types now use a
  cached simple-name index, qualified namespace segments resolve from available
  semantic state, and cold consumer-local hovers recover correctly in files
  partitioned for local macro declarations.
- VS Code and the language server now treat a source file outside evaluated
  `.rvnproj` items as an isolated file-based application. Loose files no longer
  leak declarations into one another or nearby projects, standalone snapshots
  receive the standard prelude, and Run Active File/Project invokes `rvn run`
  in an interactive terminal.
- Added first-class file-based applications through `rvn run <file.rvn>` and
  the `rvn <file.rvn>` shorthand. Arguments after `--` reach `Main`, process
  exit codes are preserved, and one-shot compilation artifacts are isolated
  from the source tree and cleaned after execution. A first-line
  `#!/usr/bin/env rvn` shebang is preserved as trivia, enabling executable
  Raven files on Unix-like systems.
- Macro completion items now carry `IMacroSymbol` and map to VS Code's distinct
  snippet icon instead of appearing as ordinary classes or untyped text.
- Added compiler symbols for loaded and intrinsic macros. `nameof` now accepts
  macro names and preserves the resolved alias or canonical spelling, while
  `typeof` reports a dedicated diagnostic when its operand resolves to a macro.
- Added namespace-qualified macro invocation and import-scoped macro aliases.
  Compiler-provided `Raven.Macros.Quote` and `Raven.Macros.Compile` expose the
  `quote` and `compile` aliases through `import Raven.Macros.*`; local names can
  shadow imported aliases, while qualified invocation remains an escape hatch.
  Argument-style bang invocations such as `twice!(21)` no longer require an
  empty token-tree body, and invocable macro samples now use this preferred
  form.
- Fixed expanded-document commands for projects containing authored
  `macro` declarations. `rvn dev syntax --syntax-view expanded` and
  `rvn dev macros` now resolve the workspace document's projected compilation
  tree, expand every sibling macro invocation, and preserve line breaks after
  multiline token-tree invocations.
- Fixed language-server hover inside authored `macro` declarations.
  Their signature semantic model now provides method-like body scopes, so
  parameter declarations, locals, references, member access, and invocations
  resolve without consulting the lowered macro implementation tree.
- Made authored `macro` declarations first-class incremental executable
  owners. Signature and body edits now invalidate their semantic state without
  discarding unrelated state, and language-service queries recover through
  malformed intermediate edits instead of reusing stale parameters or locals.
- Prevented authored macro parameters and attached-target names from
  colliding with compiler-generated adapter locals during local macro lowering.
- Updated the Playground metaprogramming sample to use native macro declarations
  with real `ExpressionSyntax` and `IMacroTokenStream` parameters, and made
  local macro partition emission work entirely in memory under WebAssembly.
- Added type-directed `ExpressionSyntax` parameters to macro declarations. They project
  authored invocation arguments as `ExpressionSyntax` and can be mixed with
  ordinary typed values, while semantic symbols and runtime parameter
  descriptors expose the shared `MacroParameterRole`.
- Added native token-stream inputs to macro declarations. An
  `body: IMacroTokenStream` parameter selects token-tree invocation syntax and
  binds the raw body, while the remaining parameters continue
  to use the typed caller-supplied argument model.
- Added a compiler-normalized macro definition descriptor shared by provider
  registration, synthesized symbols, validation, completion, signature help,
  and hover. Legacy class-authored macro contracts are adapted once at
  registration instead of being interpreted independently by each consumer.
- Made `macro` declarations executable as same-compilation argument-style
  and attached macros. Attached declarations mark one ordinary typed parameter,
  such as `on property: PropertyDeclarationSyntax`, and ordinary synchronous bodies can
  conditionally combine `expand`, `replace`, and `introduce` contribution
  statements. The compiler lowers them to isolated provider adapters and typed
  parameter objects while preserving `IMacroDeclarationSymbol` as their semantic
  identity.
- Removed the separate macro target-clause syntax. Attached target bindings now
  participate in the shared parameter-role model as `AttachedTarget`, with
  diagnostics for duplicate targets, defaults, unsupported syntax types, and
  malformed declarations that remain queryable by language services.
- Macro syntax return annotations now project to invocable grammar targets.
  `ExpressionSyntax`, `StatementSyntax`, their union, and category-untyped
  `SyntaxNode` expose normalized invocation flags; unsupported semantic return
  types and attached/invocable contradictions produce declaration diagnostics.
- Fixed declaration skeleton binding for union-type signatures so compiler API
  symbols retain their `System.Union<...>` return shape instead of falling back
  to the supplied default type.
- Made the Playground own and serve its theme stylesheet directly so local
  development and standalone subpath deployments use the same asset URL.
- Reduced the Playground header to a compact Raven mark beside its title so the
  complete desktop workspace fits without page-level scrolling on typical
  laptop viewports.
- Replaced the Playground's native example selector with a themed, searchable
  picker that organizes samples into a Basics section and feature-focused
  groups.
- Added expression-form pattern binding with
  `if let pattern = value { ... } else { ... }`. It uses the same pattern and
  capture semantics as the existing statement form, scopes captures to the
  successful branch, and computes its result from the two branch values.
- Added compiler-integrated conditional compilation with `#if`, `#elif`,
  `#else`, and `#endif`. Conditions support defined symbols, `true`/`false`,
  parentheses, and Raven `not`/`and`/`or` operators (with
  `!`/`&&`/`||` aliases). Symbols flow from MSBuild `DefineConstants` or the
  `rvnc --define` option, inactive source remains lossless disabled trivia, and
  the VS Code extension highlights directives and dims inactive code.
- Added a Roslyn-inspired syntax tree visualizer to the VS Code extension. The
  Explorer view presents compiler-produced nodes, tokens, trivia, property
  roles, spans, raw kinds, missing elements, and diagnostics; supports authored
  and fully macro-expanded trees; and opens the complete expanded source when
  switching to the expanded tree.
  `rvn dev syntax` now exposes the structured JSON and source-override contract
  used by the view.
- Namespace-level types, delegates, unions, and extension declarations now
  default to `internal`; `public` explicitly exports them from the assembly and
  is no longer diagnosed as redundant in that position. Type members,
  including nested types, default to `public`, while Raven.Core now marks its
  exported declarations explicitly. The former `MembersPublicByDefault`
  compilation/project option and its CLI switches have been removed.
- `use` bindings no longer report `RAV9027` merely because their bound value is
  not read; establishing the disposal lifetime counts as the declaration's
  intended use.
- Added raw-body token-tree expression macros with `name!{ ... }` syntax,
  lossless DSL body capture, body-relative diagnostics, and helpers for parsing
  the complete body or selected embedded spans as Raven expressions. Macro
  bodies bypass ordinary Raven tokenization, while expansion continues through
  normal semantic binding and emit.
- Added the alternate `name! { ... }` spelling for token-tree expression
  macros. It has a dedicated syntax node while sharing macro binding,
  expansion, completion, and language-service behavior with `name!{ ... }`.
- Added `SyntaxToken.RawKind`, macro-local token reclassification through
  `WithRawKind`, and detached custom-token construction without changing
  ordinary Raven `SyntaxKind` classification or lexing.
- Added replaceable macro token streams that emit `SyntaxToken`, including a
  default Raven-lexer-backed stream, macro-local keyword/reserved-word overlays,
  and compiler-discovered custom stream providers for DSL-specific lexers.
- Added typed token-tree macro inputs through
  `ITokenTreeMacro<TParameters>`, allowing validated positional or
  named arguments before an unrestricted raw DSL body.
- Added compiler-owned typed macro parameter descriptors and named-argument
  completion for attached, argument-style, and token-tree macros.
- Added context-aware macro-name completion for incomplete invocations.
  Typing `#` in an expression offers only invocable and token-tree macros;
  typing it in a declaration offers only attached macros and inserts the
  complete `#[Macro]` attribute form.
- Added a Raven-authored `guard!{ unless <expression> }` sample as the
  token-tree macro MVP, demonstrating macro-local keywords, embedded Raven
  expression parsing, direct lowering, and end-to-end execution.
- Extended the token-tree macro sample with
  `choose!{ test ... then ... otherwise ... }`, demonstrating multiple
  macro-local clauses, independently parsed Raven fragments, body-mapped
  missing-clause diagnostics, and direct lowering to an `if` expression.
- Added a minimal LINQ-like `#query` macro sample with one `from`, optional
  `where`, and one `select` clause, directly lowering caller-scoped Raven
  fragments to ordinary `Where`/`Select` calls and authored range-variable
  lambdas.
- Added diagnostic-bearing embedded Raven expression parsing for token-tree
  macros. `ParseExpressionResult` returns recovered syntax plus immutable
  native parser diagnostics mapped to the authored invocation, while the
  existing `ParseExpression` convenience API remains available.
- Added complete-body and selected-span Raven statement parsing for token-tree
  macros. `ParseStatement` returns recovered `StatementSyntax`, while
  `ParseStatementResult` also retains native authored-source diagnostics and
  rejects trailing input.
- Added compiler-owned macro signature help for typed attached, invocable,
  and token-tree invocations. The semantic model now exposes normalized macro
  parameters and the active argument, and the language server presents that
  result including token-tree body shape.
- Added the initial `macro` declaration boundary at compilation-unit and
  namespace-member scope. It uses a dedicated
  `MacroDeclarationSyntax`, treats `macro` contextually, and exposes a
  distinct `IMacroDeclarationSymbol` with macro-owned parameters, generic
  parameters, constraints, and call-site return type. Macro declarations do not
  implement `IMethodSymbol`, enter ordinary runtime method binding, or support
  `async`/`await`; semantic activation and lowering remain future work.
- Added the compiler-owned expression-only `quote!{ ... }` intrinsic. It
  preserves tokens and trivia, rejects malformed or trailing input at authored
  locations, expands to fully qualified `SyntaxFactory` construction, and
  participates in macro-name completion without a plugin reference.
- Added `#(expression)` holes inside expression quotes. Holes are discovered
  through the macro token stream without changing Raven lexing, accept ordinary
  Raven expressions that bind as `ExpressionSyntax`, preserve surrounding
  quote trivia, and retain native diagnostics at authored locations.
- Added `compile<TDelegate>! { expression }`, which applies the `quote!` syntax
  and hole model, compiles the resulting Raven expression at runtime, and
  returns a strongly typed delegate. Compiler and SDK builds now add
  `Raven.CodeAnalysis` and runtime compiler dependencies on demand for the
  intrinsic while respecting an explicit project reference.
- Migrated the Raven-authored sample `#add` procedural macro to construct its
  expansion with `#quote` and argument-expression holes, validating quote while
  compiling a macro plugin and loading that plugin in a consuming project.
- Centralized compiler-provided macro registration in the compiler's default
  macro environment and added `MacroReference.CreateFromImage`, allowing emitted
  Raven macro plugins to be activated directly from memory as a foundation for
  same-project macros and the Playground.
- Added an explicit compile-time-only macro source partition to `Compilation`.
  `AddMacroSyntaxTrees` compiles Raven macro declarations in memory before
  consumer binding, reports partition diagnostics through the consumer
  compilation, includes local macros in completion, and excludes plugin
  implementation types from runtime emit.
- Added automatic direct-declaration discovery for same-project macros. Macro
  interface implementations move into the compile-time partition through
  compiler, Workspace, and SDK compilation paths, while retaining
  semantic-model access and requiring neither a `RavenMacro` item nor an
  explicit compiler-contract project reference.
- Retired the transitional consumer-authored `RavenMacro` project item.
  Reusable compiler-plugin providers now use ordinary marked project,
  assembly, or package references; project loaders report migration guidance
  when the removed item is encountered.
- Removed the transitional `IRavenMacroPlugin` aggregation contract and
  `[LocalMacroPlugin]` source marker. Macros are now registered directly as
  `IMacroDefinition` implementations.
- Made macro category classification compiler-owned. Definitions implement
  exactly one category-specific macro interface, and `MacroFacts` derives
  `MacroKind` without a macro-overridable discriminator property.
- Moved macro target applicability to `IAttachedDeclarationMacro`, removing
  redundant `MacroTarget.None` implementations from invocable and
  token-tree macros while retaining normalized queries through `MacroFacts`.
- Added focused sample projects for custom macro token streams and quote-based
  macro expansion.
- Applied nominal-type macro replacements to base/interface binding, allowing
  an attached macro to add a real interface contract alongside generated
  members.
- Migrated the remaining C# macro sample providers to Raven-authored macro
  projects.
- Renamed project sample files around their entry point, program, primary type,
  or related type group instead of using `main.rvn` universally.
- Changed `MacroReference` to expose a cached immutable `Macros` snapshot so
  compiler and tooling queries reuse the same definition instances.
- Kept collectible macro assembly contexts alive for the lifetime of their
  cached macro snapshots, preventing referenced helper assemblies from failing
  to load when collection occurs before expansion.
- Made VS Code language-server builds on extension activation opt-in. The
  extension now starts an existing workspace or packaged server immediately by
  default instead of blocking activation on a full compiler dependency build.
- Added declaration-granular same-project macros through `[LocalMacro]`.
  Marked top-level declarations are compiled and activated separately while
  ordinary declarations in the same source remain runtime code, enabling macros
  to be declared and consumed in one Playground buffer.
- Reused emitted same-project macro partition artifacts across consumer-only
  incremental edits, while invalidating them for macro or reference changes and
  remapping cached partition diagnostics to the current syntax-tree projection.
- Added `RAVM003` for local macro implementations that depend on consumer
  declarations, identifying the compile-time activation cycle at the authored
  reference in both dedicated and mixed-source macro layouts.
- Added position-aware semantic-model lookup for mixed local-macro documents.
  `Compilation.GetSemanticModel(tree, position)` and
  `Document.GetSemanticModelAsync(position)` now route macro declaration
  positions to the current macro projection while preserving the consumer model
  for ordinary source positions and existing positionless calls.
- Routed language-server hover and completion through the position-aware
  semantic projection, enabling ordinary Raven symbol information and member
  completion inside same-buffer local macro implementations.
- Routed language-server definition, references, and rename through the
  position-aware semantic projection. Reference search now scans both
  compiler-owned projections of a mixed document while returning edits and
  locations against the original authored source.
- Made workspace analyzer execution projection-aware for mixed local-macro
  documents. Syntax-node, symbol, operation, and syntax-tree actions now see
  both ordinary consumer code and Raven macro implementation code with the
  semantic model that owns each projection.
- Added `InvocableMacroExpansionResult` factory methods for expression
  results, forwarded parser diagnostics, macro-authored diagnostics, and
  combined diagnostic results. The built-in `#quote` macro and Playground
  local-macro example now use the factory path.
- Added matching `MacroExpansionResult` factories for attached declaration
  replacement, introduced members, peer declarations, and diagnostic-only
  results. Mutable result properties remain available for compatibility.
- Stabilized attached property replacement binding so declaration-pass
  accessor skeletons are completed once and later binds reuse the registered
  accessor symbols. Replacement properties now expose the same getter and
  setter identities through both the property and containing type.
- Improved typed macro failure diagnostics by unwrapping reflection invocation
  failures. Attached and invocable macro authors now see their underlying
  exception message at the authored macro name instead of a generic reflection
  wrapper message.
- Made attached and invocable macro expansion cancellation-aware. Direct
  and reflection-wrapped cancellation now propagates to the compiler caller,
  does not produce `RAVM020`, and does not cache a failed expansion, allowing a
  later uncanceled request to retry normally.
- Added the provider-owned `[assembly: RavenCompilerPlugin]` marker for
  reusable Raven macro projects. Consumers can now use an ordinary
  `ProjectReference`; the workspace builds and activates marked providers as
  compiler plugins without adding them as runtime project references or
  scanning unmarked dependencies.
- Added deterministic macro export manifests through repeatable
  `[assembly: RavenCompilerPlugin(typeof(MacroType))]` markers. File, assembly,
  and in-memory macro references now select direct macro definitions, retain
  bare-marker fallback discovery, and report invalid manifests as `RAVM001`.
  Same-project macro partitions discover direct definitions without an
  assembly export marker.
- Added provider-marked C# compiler-plugin project references. Raven projects
  can now consume a C# macro provider through an ordinary `ProjectReference`;
  the project system builds and activates marked providers without adding them
  to the consumer's runtime reference graph or scanning unmarked dependencies.
- Added compiler-owned discovery of marked portable assembly references.
  Direct DLL and resolved package references now join the same active macro
  registry as explicit and same-project macros after a metadata-only marker
  check; unmarked assemblies are never activated or searched for macro types.
- Added split NuGet package support for compiler plugins. Consumer binding now
  retains a package's `ref/<tfm>` assembly while a marked `lib/<tfm>`
  implementation is activated separately as a macro reference. Macro helper
  assemblies shipped beside the implementation are resolved without requiring
  an application `.deps.json`; runtime assets supplied by transitive NuGet
  packages are carried as private identity-checked macro dependency probes
  rather than consumer metadata references.
- Deferred assembly custom-attribute emission until source type builders and
  members exist, allowing assembly attributes such as macro manifests to carry
  `typeof` values that refer to types declared in the same Raven assembly.
- Added runnable Playground examples for constructing syntax with `#quote` and
  for defining local attached, argument-style expression, and token-tree
  expression macros.
- Prevented incomplete recovered source symbols from aborting external
  documentation emission when no stable documentation member ID can be built.
- Changed `Compilation.AddReferences` to append metadata references, matching
  its Roslyn-style additive contract instead of replacing existing references.
- Clarified that Raven-authored enums are closed by default for declared-member
  match exhaustiveness, with no source modifier, and locked complete enum
  matches with focused semantic coverage.
- Documented the typestate pattern with phantom marker types, a state-erased
  base class, and state-specific extensions, and added a runnable Playground
  connection-lifecycle example.
- Changed `RavenQuoter` to emit Raven `SyntaxFactory` construction code by
  default, with explicit C# output available through `RavenQuoterOptions`.
- Added a Raven-themed DocFX site with a dedicated carousel of language samples,
  compact documentation navigation, VS Code-style Raven syntax highlighting,
  and shared light/dark design tokens used by RavenDoc and the Playground.
- Added compiler-owned Markdown classification for Raven documentation
  comments and dedicated language-server semantic tokens for tags, headings,
  links, inline code, and fenced code. Tag-like text in code remains literal.
- Refreshed the `markdown-docs` library/consumer sample to demonstrate default
  dual output, Raven-native role aliases, links, headings, inline code, and
  fenced Raven examples without redundant project configuration.
- Added the format-neutral `RavenDocumentation` compiler API. Markdown and XML
  inputs now normalize into Raven-owned section and association roles before
  XML projection, with a small compatibility alias set including `@parameter`,
  `@result`, and `@throws`.
- Raven library projects now emit both Raven Markdown documentation sidecars
  and compatible .NET XML documentation by default. Raven consumes Markdown
  first and falls back to XML for libraries without Raven documentation;
  Markdown remains the default source comment format and XML authoring remains
  explicit.
- `Raven.Core` now emits and ships `Raven.Core.xml`, with documentation for its
  public types, carrier members, LINQ helpers, JSON converters, and framework
  projection adapters. Projected framework methods forward their adapter
  documentation so hover can present the Raven-facing `Option`/`Result`
  behavior.
- XML documentation emission now handles source-field metadata names safely,
  and MSBuild-relative default documentation paths resolve without duplicating
  the intermediate output directory.

- Updated the ASP.NET Core samples for .NET 11 Preview 6 union request,
  response, streaming, JSON persistence, and OpenAPI `anyOf` support.

- Restrict .NET 11 runtime-async method metadata to Task-like methods so async
  iterators remain valid CLR types.

- Allow multiline fluent expressions in typed `let ... else` declarations,
  including unparenthesized awaited invocations.

- Added Roslyn-shaped source generator APIs, dedicated workspace generator
  references, and `.rvnproj` `<Analyzer>` / `<SourceGenerator>` assembly items
  that run extensions in normal project builds.

- Reorganized spans, stack allocation, ref structs, ref safety, and unsafe
  interop into a dedicated systems-programming documentation section so these
  specialized features no longer dominate the core language path.

- Added first-class `Span<T>` and `ReadOnlySpan<T>` support across stack
  allocation, covariant conversions, generic inference, overload resolution,
  indexing, mutation, slicing, iteration, and span-targeted collection
  expressions, with `Memory<T>` and `ReadOnlyMemory<T>` interoperability.
- Added unsafe pointer-producing stack allocation with
  `stackalloc T[count]`, including runtime-sized allocations, unmanaged element
  validation, integer-count diagnostics, direct `localloc` emission, and safe
  natural `Span<T>` or explicit `ReadOnlySpan<T>` targets.
- Rejected returning `stackalloc` storage through direct expressions, locals,
  and simple pointer or span aliases while preserving returns of spans backed
  by parameters or managed arrays.
- Added `ref struct` declaration syntax and source-symbol classification,
  including modifier validation and consistency checks across partial
  declarations, and emitted the standard `IsByRefLikeAttribute` metadata for
  both generic and non-generic ref structs.
- Added `readonly ref struct` classification and `IsReadOnlyAttribute`
  emission, with diagnostics for mutable instance storage and inconsistent
  partial declarations.
- Added ref fields with `&T` field types inside ref structs, including semantic
  restrictions, symbol API classification, and standard CLR `BYREF` field
  signatures.
- Rejected returning ref structs that contain references to method locals or
  `stackalloc`-backed ref-like fields, including through simple local aliases,
  while allowing caller-owned references and spans supplied by parameters.
- Added the `allows ref struct` generic anti-constraint, including source
  semantic classification and the standard CLI `AllowByRefLike` metadata flag.
- Applied ref-like storage, capture, async, and iterator safety rules to type
  parameters declared with `allows ref struct`, not only to concrete ref-like
  named types.
- Allowed managed-reference dereferences in safe code while retaining unsafe
  diagnostics for raw pointer dereferences.
- Rejected ref fields whose referent is itself ref-like or is a generic type
  parameter that allows ref structs.
- Diagnosed misplaced, duplicated, and `class`-conflicting
  `allows ref struct` anti-constraints in both inline and `where` constraint
  lists.
- Recognized `ScopedRefAttribute` on consumed .NET parameters and exposed the
  result through the Roslyn-like `IParameterSymbol.ScopedKind` API, including
  constructed generic symbols.
- Added `scoped` parameter syntax and source-symbol classification for both
  scoped ref-like values and by-reference parameters.
- Emitted `ScopedRefAttribute` for explicitly scoped parameters when required
  by the C# metadata contract, including generic-safe metadata round trips.
- Rejected returning scoped ref-like parameters through direct expressions or
  local aliases.
- Applied C#-compatible implicit scoped defaults to `out` parameters and `ref`
  parameters of ref-like type, including metadata classification and emission.
- Highlighted contextual `scoped` parameter modifiers in both semantic tokens
  and the VS Code TextMate grammar without reserving identifier uses.
- Added Raven-native `scoped val`/`var`/`let`/`const` local syntax, scoped-value
  versus scoped-reference symbol classification, and editor highlighting.
- Diagnosed `scoped` local declarations whose resulting type is neither
  ref-like nor by-reference.
- Diagnosed by-value `scoped` parameters of non-ref-like type while permitting
  ordinary types behind `scoped ref`, `in`, and `out`.
- Rejected returning scoped ref-like locals directly or through ordinary local
  aliases.
- Propagated scoped-local escape provenance through ref-like field containment.
- Propagated scoped provenance into ref-like call results through receivers and
  unscoped parameters, while excluding arguments to scoped parameters.
- Rejected capturing scoped parameters and locals in lambdas or local
  functions, including scoped references to ordinary value types.
- Rejected scoped parameters and locals that would remain live across `await`
  or `yield` suspension points.
- Prevented overrides and explicit interface implementations from weakening a
  scoped parameter contract while allowing implementations to strengthen it.
- Required partial method declarations and implementations to agree on each
  parameter's scoped contract.
- Preserved scoped parameter attributes on emitted delegate `Invoke` methods,
  including generic delegates that allow ref-like type arguments.
- Rejected assignments that expose scoped values through by-reference
  parameters or fields of `self` and by-reference receivers.
- Enforced scoped indexer parameter contracts across overrides and explicit
  interface implementations.
- Correctly materialized value-type `self` when Raven methods request its value
  while preserving the managed receiver for address-based access, keeping
  generic `Option` and `Result` instance behavior portable across runtimes.
- Materialized empty union cases through their enclosing carrier during `?`
  propagation, preventing `None` from being returned with the incompatible
  case-only runtime layout.
- Computed async resume dispatch from the fully lowered protected-region tree
  and entered nested guards at their boundaries, preventing branches into
  `try` regions for `try? await` and Result propagation.
- Lowered non-`use` async bodies before suspension rewriting so a `try await`
  expression consumed by a match cannot acquire an unguarded protected region.
- Emitted sequential storage for unions containing managed references while
  retaining compact explicit storage for unmanaged-only unions, preventing
  invalid overlapping object/value fields across runtimes.
- Projected `DateTimeOffset`, `DateOnly`, `TimeOnly`, and `TimeSpan`
  `TryParse(string)` methods as `Option<T>` values.
- Added `lock expression { ... }` statements, lowering to exception-safe
  `System.Threading.Monitor` acquisition and release.
- Added playground samples showing guarded deconstruction in `for` iteration
  and pattern-bound `while let` consumption of a domain event stream.
- Added a contextual playground sample for mixed-era shipment references using
  a type union with target-typed construction.
- Prevented async lowering from redirecting synthesized state-machine receivers
  through their own hoisted receiver field, producing portable async-iterator IL.
- Added a cold-chain monitoring playground sample using `yield` and `await for`
  to consume an asynchronous stream.
- Added a webhook-routing playground sample that jointly matches dictionary
  metadata and sequence-shaped request paths.
- Recovered statically bound sequence types when matching nested tuple elements,
  so sequence patterns compose with dictionary and other structural patterns.
- Made cold metadata member lookup include explicit-interface properties and
  enabled middle-rest sequence deconstruction over `ImmutableArray<T>`.
- Kept parenthesized tuple patterns on tuple code generation when their runtime
  types also expose indexable interface members, preserving composed structural
  patterns across desktop and WebAssembly runtimes.
- Added a playground sample that scopes `HttpClient` with `use`, loads the
  deployed example catalog, deserializes its JSON, and models outcomes as a
  union.
- Preserved collection element types while resolving competing overloads so
  generic enumerable overloads such as `Task.WhenAll([task1, task2])` infer
  their type arguments instead of prematurely widening the elements.
- Made the WebAssembly playground await synthesized async top-level entry
  points directly instead of invoking their synchronously blocking console
  bridge.
- Added a checkout playground sample that starts independent warehouse stock
  lookups together and awaits their results before presenting availability.
- Added an order-boundary playground sample showing `Result` conditional
  access and implicit error conversion during propagation.
- Added a price-import playground sample that captures exceptions from a
  throwing .NET API as typed results with `try?`.
- Made `Result` propagation extract its error union case structurally instead
  of depending on `UnwrapError`, preserving failure behavior across runtimes.
- Added a dispatch-planning playground sample built with immutable collection
  comprehensions, filtering, and collection spreads.
- Added a contextual playground sample that models fulfillment routes as a
  sealed class hierarchy with shared behavior, property patterns, and
  exhaustive matching.
- Emitted closed-hierarchy metadata without runtime constructor inspection, so
  sealed class hierarchies compile in WebAssembly.
- Prevented Monaco's automatic layout from repeatedly increasing the playground
  workspace height by giving the desktop workspace a bounded viewport-relative
  height and sizing the editor through flex layout.
- Made the playground load Hello World deterministically on startup and added
  shareable source URLs through a base64url `source` query parameter and Share
  command.
- Expanded the playground catalog with contextual examples of `Option` and
  `let ... else`, framework parsing projected into typed flow, higher-order
  functions, and `Result` propagation.
- Resolved the playground's embedded .NET reference assemblies from MSBuild's
  selected targeting pack instead of assuming its patch version matched the
  browser runtime pack. Static builds now fail early if `System.Runtime` is
  absent, and browser coverage executes every registered example.
- Made PE attribute discovery tolerate missing transitive metadata dependencies,
  preventing wildcard namespace imports from crashing browser compilation when
  a nonessential attribute assembly cannot be resolved.
- Emitted nullable metadata through raw custom-attribute blobs instead of
  runtime constructor inspection, allowing user-defined unions and other
  nullable shapes to compile under browser WebAssembly.
- Made repository-local Raven MSBuild targets honor the active build
  configuration when locating the compiler host and Raven.Core, so clean
  Release builds no longer incorrectly require Debug artifacts.
- Published the browser playground beneath `/playground/` in the same GitHub
  Pages artifact as the documentation site, with top-level documentation links
  and a relocatable static base path.
- Added a playground-owned example catalog loaded from static files, allowing
  curated Raven programs to be registered and updated independently of the
  browser-hosted compiler code. Browser coverage compiles every registered
  example.
- Made playground completion visible and responsive by debouncing member-prefix
  requests, explicitly opening Monaco suggestions after a short pause, and
  avoiding uncancelable WebAssembly completion work on ordinary keystrokes.
  Global completion remains available through `Ctrl+Space`.
- Prevented equivalent synthesized methods from producing duplicate CLR method
  definitions during emission. Raven.Core union carriers such as `Result<T, E>`
  now emit a single executable `ToString` body instead of a bodyless method
  that could fail at runtime with `BadImageFormatException`.
- Aligned the WebAssembly playground's compilation environment with `rvnc` by
  sharing the standard generated prelude, referencing Raven.Core, and compiling
  against the .NET reference assemblies. Record equality synthesis now accepts
  equivalent nullable and non-nullable metadata representations of
  `object.Equals`, preventing platform-specific missing-member diagnostics.
- Reused the WebAssembly playground's emitted assembly when Compile and Run
  target the same immutable compilation snapshot, avoiding redundant browser
  emission while preserving incremental recompilation after edits.
- Reduced one-file compiler latency by indexing extension-conversion containers
  directly from referenced assembly metadata instead of loading conversion
  members across every referenced type.
- Added a static-hostable Blazor WebAssembly playground starter with a Monaco
  editor, Raven TextMate highlighting, separate Compile and Run commands, and
  in-browser compilation and execution of emitted Raven assemblies. A
  repository-owned browser smoke test covers the release-published static site,
  compiler-backed Monaco completion, diagnostics, and emitted-program output.
  The browser host advances an ordinary Raven workspace and reuses its current
  compilation across editor requests and explicit compilation.
- Removed two browser-WebAssembly blockers from compiler metadata loading:
  assembly identities are read from portable executable metadata where runtime
  assembly-loading APIs are unavailable, and unavailable runtime nullability
  reflection falls back to explicit nullable metadata.
- Added dotted property paths in property patterns. For example,
  `Foo { Item.Size: 2 }` is shorthand for
  `Foo { Item: { Size: 2 } }`. Completion and hover resolve each property-path
  segment against its receiver type, including while a dotted path is being
  typed.
- Removed the experimental trailing-block call syntax and its builder/receiver
  DSL infrastructure from the main language. Function values use ordinary
  function-expression syntax.
- Restored brace object initializers as a distinct construct: `Foo { Name =
  "Foo" }` selects a parameterless constructor, while `Bar("Foo") { Age = 42 }`
  initializes an object after an explicit constructor call. `value with { ... }`
  remains the separate non-destructive copying form.
- Made incremental document diagnostics independent of prior semantic queries
  by declaring same-document member signatures before binding executable code.
- Added the initial distribution contract: platform SDK archive builders,
  relocatable compiler/MSBuild assets, `rvn sdk path`, installed-SDK discovery
  in VS Code, a universal VSIX builder with a bundled language server,
  checksum-verifying installers, and automated multi-platform release builds.
  Packaged `rvn`, `rvnc`, and VSIX artifacts now share the release version;
  both command-line tools expose it through `--version`.
- Added `rvn doctor` to diagnose the .NET SDK and required Raven SDK files.
- The VS Code extension now offers SDK installation instructions when build,
  run, and debug tooling is unavailable, while retaining bundled editor support.
- Locked the built-in union C# surface and serialization contract with direct
  C# construction/extraction coverage: payload-first JSON remains the standard
  behavior, while tagged Raven serialization requires explicit opt-in.
- Highlighted constructor-form `init(...)` declarations and primary-constructor
  access modifiers in the VS Code TextMate grammar.
- Preserved keyword highlighting for parenthesized patterns such as `if let
  (...)`, `while let (...)`, `for let (...)`, and `value is (...)` in both the
  VS Code TextMate grammar and the DocFX site highlighter.
- Removed `trait` as an alias for extension declarations; use `extension`.
- Added the first generic instance framework projection:
  `Dictionary<TKey, TValue>.TryGetValue(key) -> Option<TValue>`. Missing keys
  become `None`, while constructed value-type nullability is preserved.
- Projected `Guid.Parse(string)` as `Result<Guid, FormatException>` and
  `int.Parse(string)` as `Result<int, FormatException | OverflowException>`.
  Null-argument exceptions that require forcing null through the non-null Raven
  signatures now propagate as faults rather than ordinary result errors; the
  legacy lowercase `int.parse` Raven.Core helpers remain removed.
- Added default-on framework API projections for the simplest `TryParse`
  overloads on `int`, `long`, `double`, `decimal`, `Guid`, and `DateTime`.
  Raven presents these as `Option<T>`-returning methods; projects can set
  `RavenFrameworkProjections` to `None` to restore the ordinary CLR surface.
  The exact mappings and failure recipes live in a versioned compiler catalog;
  stable projection IDs bind each catalog entry to its attributed Raven.Core
  bridge without relying on extension-method precedence.
- Added projection-specific diagnostics for missing, duplicate, and
  structurally incompatible framework projection bridges.
- Validated built-in projection source and bridge methods against their full
  reflected CLR signatures, including generic arguments and ref-kinds.
- Presented receiver-specific projection overloads in signature help and
  receiver-owned Raven signatures in hover, without exposing CLR `out`
  overloads; loose-file language-server projects now preserve the workspace's
  configured target framework when resolving framework and Raven.Core metadata.
- Added the first same-signature `Parse -> Result` projection for
  `Int32.Parse(string)`, with explicit null, format, and overflow mappings.
- Added Rust-style `let pattern = expression else { ... }` declarations. The
  `else` branch must exit, and successful pattern bindings remain available in
  the surrounding scope. Documentation now promotes `if let` and `let ... else`
  for binding-oriented control flow while retaining `is` for boolean pattern
  expressions.
- Preserved target typing for ordinary typed `let` declarations after their
  unification with pattern-declaration syntax, including shorthand union cases
  in `if` expression branches.
- Recognized interface implementations inherited from metadata base classes,
  avoiding spurious missing-member diagnostics on derived Raven classes.
- Ordered language-server diagnostic presentation per document and rejected
  older editor versions, preventing recovery diagnostics from reappearing
  after a newer compiler pass has cleared them.
- Invalidated reused metadata load contexts when a portable reference is
  rebuilt at the same path, preventing editor semantic requests from repeatedly
  failing after project outputs such as `Raven.Core.dll` change.
- Added `RAV1026`, a warning for lists that inconsistently mix comma and newline
  separators. Union case and enum member lists now diagnose the mixed style
  while continuing to parse both forms.
- Finite union payload products now understand `not`, `and`, and `or`
  combinators when proving collective case coverage. Removed the superseded
  binder-owned exhaustiveness implementation so diagnostics and semantic
  queries cannot drift between separate checking paths.
- Missing-case diagnostics now identify uncovered alternatives inside wholly
  or partially unmatched finite union payloads, such as
  `Error(OverflowException)` and `Error(.ServiceUnavailable)`, instead of
  collapsing the payload coverage to `Error`.
- Exhaustiveness analysis now proves complete positional tuple matches when
  tuple elements form a bounded finite product of booleans, enums, nested
  tuples, or discriminated unions, including nullable tuple carriers and
  pattern combinators.
- Top-level `not` and `and` patterns now participate in discriminated-union
  and enum exhaustiveness, including complements of payload cases whose
  payload domains are not themselves finite.
- Closed type unions and sealed hierarchies now apply conservative
  none/some/all coverage algebra to `not` and `and` patterns. Nullable domains
  likewise recognize `null`/`not null` as complementary coverage.
- Constant-true nested guarded patterns now contribute their underlying
  coverage, while dynamic or false guards remain conservative. A rest-only
  sequence pattern is recognized as total for a compatible sequence input,
  and reachability diagnostics use the same shared catch-all classification.
- Compile-time-true match-arm guards now contribute consistently in every
  domain, including `bool` and catch-all reporting. The singleton `unit` and
  null-only domains are analyzed explicitly.
- Match diagnostics and `SemanticModel.GetMatchExhaustiveness` now use one
  authoritative evaluator across boolean, nullable, enum, union, sealed
  hierarchy, structural, and numeric pattern domains. Diagnostics report every
  missing semantic case returned by the API, while flow-sensitive struct-union
  default-state handling remains limited to catch-all reachability warnings.
- Match diagnostics and the semantic exhaustiveness API now use the same
  interval analysis for integral comparison, range, `not`, `and`, and `or`
  patterns. Complementary numeric arms can prove a match exhaustive, guarded
  arms remain conservative, and a redundant catch-all is reported after full
  explicit coverage.
- Match exhaustiveness now combines nested discriminated-union case patterns,
  so arms such as `.Error(.WrongCredentials)` and
  `.Error(.ServiceUnavailable)` can collectively cover the complete `Error`
  payload without requiring a discard arm. Finite `bool` payloads and bounded
  Cartesian combinations of multiple finite payloads are analyzed likewise.
- Adopted `let`/`var` as the standard spelling for lexical bindings while
  retaining `val`/`var` for properties and signature-like declarations. A
  `let` local remains semantically read-only and is displayed as `val` by hover
  and symbol presentation. The former optional `PreferValInsteadOfLetAnalyzer`
  was replaced by the optional `PreferLetInsteadOfValAnalyzer` (`RAV9035`) and
  its code fix. `RAV9004` and its code fix are now provided by
  `VarCanBeLetAnalyzer` and recommend `let` when a lexical `var` is never
  reassigned.
- Async-iterator method declarations now suspend incomplete awaits in
  `MoveNextAsync` and return a
  pending `ValueTask<bool>` instead of synchronously blocking in
  `TaskAwaiter.GetResult()`. Their kickoff methods now carry
  `AsyncIteratorStateMachineAttribute` metadata, so async streams such as the
  greenhouse telemetry sample no longer occupy the caller thread while
  awaiting delays or I/O.
- Added primary-constructor accessibility modifiers after the type name and any
  type parameters, e.g. `record struct Year private (Value: int)`. Constructor
  accessibility is independent of accessibility on promoted parameters, so
  records and other primary-constructor types can expose data while restricting
  construction to factories or the containing assembly.
- Improved language-server recovery after rapid edits by keeping analyzer
  diagnostics on the active compiler snapshot and forwarding reusable
  incremental semantic state across intermediate snapshots.
- Reduced analyzer latency by enumerating narrowly registered expression-statement
  operation actions without constructing unrelated operation graphs, and by
  filtering unused-method invocation candidates before semantic lookup.
- Reused metadata load contexts across incremental compilations when portable
  metadata references are unchanged.
- Kept document diagnostics demand-driven for source declarations instead of
  eagerly declaring every project syntax tree after each edit.
- Added struct-like discriminated union cases with named payload fields, e.g.
  `case Closed { Reason: string? = null }`. Defaulted fields are optional in
  named case construction, and `.Closed { ... }` lowers through the synthesized
  case constructor rather than mutable object initialization.
- Added statement-form `loop { ... }` for unconditional loops. `break` exits the
  loop and `continue` jumps to the next iteration using the same structured
  loop rules as `while` and `for`.
- Added labeled `break label` and `continue label` for targeting enclosing
  labeled loops. Unlabeled `break` and `continue` still target the closest
  enclosing loop, and labels on ordinary statements remain `goto` targets.
- Added keyword-first `match scrutinee { ... }` as the normal match expression
  form, aligning match expressions with match statements. The older postfix
  expression form remains supported for composition cases such as
  `try expr match { ... }`.
- Added support for `[method: ...]` attributes on class, struct, and record
  declarations with primary constructors, applying them to the synthesized
  constructor metadata.
- Added unsafe block expressions, allowing `unsafe { ... }` in value-producing
  expression positions while reusing the existing scoped unsafe context rules.
- Added `RAV0404` so conditional access reports an error when `?.` is used on
  a statically non-null receiver while preserving member binding for tooling.
- Fixed interface contract diagnostics so concrete classes report missing
  required interface members such as `IDisposable.Dispose`.
- Fixed interface contract diagnostics so source explicit interface method
  implementations satisfy the required interface member even when the emitted
  method name is interface-qualified, and default interface members are not
  treated as missing required implementations.
- Fixed union case binding so bare case constructor calls require an explicit
  target type, while pattern hovers report case symbols projected from the
  matched union type arguments.
- Fixed cold language-server hover resolution for pattern locals nested in
  executable scopes such as `await for`, including both declarations and uses.
- Fixed union declaration attribute validation so source unions accept
  type-level attributes whose usage targets either class or struct carriers.
- Changed `RAV9016` member-can-be-private and `RAV9017`
  member-can-be-static analyzer diagnostics to default to informational
  suggestions. `RAV9017` no longer suggests making methods static when they
  satisfy inherited interface contracts such as `IDisposable.Dispose`.
- Added code fixes for compiler-owned match exhaustiveness diagnostics: `RAV2100`
  can insert a missing match arm, and `RAV2103` can remove a redundant catch-all arm.
- Aligned union content nullability with C# unions: Raven now tracks nullable
  parenthesized union contents from constructor/member case types, treats
  `TryGetValue(out T)` as an extraction helper instead of an extra case source
  when constructors exist, and imports nullable C# union contents from .NET 11
  metadata.
- Aligned nullable union contents with the C# access pattern: `HasValue` now
  follows `Value != null`, `null` patterns over class unions check both the
  carrier reference and active `Value`, and nullable-content parenthesized
  unions no longer expose `null` as a pseudo member type. Bare `null` no longer
  implicitly converts to nominal or Raven.Core union carriers just because one
  payload type is nullable.
- Changed plain Raven `union` declarations to synthesize struct carriers by
  default, matching the C# generated-union direction. Raven.Core `Union<...>`,
  `Option<T>`, and `Result<T, E>` now use that default struct carrier shape.
  Struct-union match exhaustiveness now follows the C# contract: declared cases
  are source-exhaustive, and the inactive `default` carrier is not treated as a
  semantic case that must be written in source. Defensive catch-all arms on
  struct unions are still allowed when local flow says the inactive carrier
  state is physically possible, but active local values report redundant
  catch-all arms. Passing a struct-union value that may still be the inactive
  `default` carrier to a struct-union parameter now reports `RAV0405` at the
  call site, so callee parameters can keep their active-value contract. Omitted
  optional struct-union arguments whose default is the inactive carrier now
  report the same diagnostic. Lowering and emit keep responsibility for
  defensive runtime fallbacks when metadata consumers or forced default carriers
  bypass Raven's source checks.
- Returning a struct-union value that may still be the inactive `default`
  carrier now reports `RAV0406` at the return boundary, preserving the same
  active-value contract for callers.
- Fixed matching over nullable union carriers (`U?`) so union case patterns are
  checked against the underlying union while `null` is treated as a separate
  nullable-wrapper case for exhaustiveness. This applies to both `union struct`
  and `union class` carriers and does not make `null` a union pseudo-case.
- Added .NET 11 C# interop coverage for Raven-produced union carriers and made
  metadata nullability loading tolerate preview reflection types that do not
  support `NullabilityInfoContext`.
- Added `SemanticModel.GetMatchExhaustiveness(MatchStatementSyntax)` so tooling
  can query the same exhaustiveness information for match statements that it
  already can for keyword-first and postfix match expressions.
- Struct-union parameters and `self` are now treated as active inside the
  callee, relying on call-site diagnostics to reject possibly inactive carriers
  before entry. Raven.Core `Option<T>` and `Result<T, E>` helpers no longer need
  source-level defensive default arms, and lowered source-exhaustive matches now
  throw when no arm matches instead of falling through with a default result.
- Raven.Core `Option<T>` and `Result<T, E>` JSON converters now serialize the
  inactive default carrier as JSON `null` instead of emitting no token or an
  empty object.
- Fixed expanded `params` argument target typing so extra positional arguments
  are bound against the params element type, including target-typed union cases.
- Fixed extension member completion after partially typed member names so
  imported metadata extension methods are offered for prefixes such as
  `widget.Dou`.
- Fixed editor compiler diagnostics after hover/inlay-style semantic queries so
  presentation-only cache entries do not cause false missing local or missing
  member errors in the same document snapshot.
- Fixed member completion for interface-typed receivers so members inherited
  through implemented interfaces are offered on values such as `IQueryable<T>`.
- Added `scripts/build-project-samples.sh` to build all source sample projects
  under `samples/projects` separately from the standalone sample compiler script.
- Converted `Raven.Core` to a normal Raven MSBuild project so it builds through
  the shared Raven language targets and participates in project references.
- Added receiver-aware pipe target completion after `|>` and in the following
  identifier, including applicable in-scope functions/static methods and
  extension methods. The language server now registers `>` as a completion
  trigger so typing `value |> ` opens the suggestion list.
- Fixed editor diagnostics after text edits so syntax diagnostics are refreshed
  from the pending document text immediately, clearing stale parser errors
  while semantic diagnostics remain deferred.
- Fixed editor diagnostic flicker while typing by translating the last computed
  snapshot diagnostics across pending edits until fresh diagnostics are ready.
- Changed `RAV0403` to report on the full `<expr>!` nullable suppression
  expression and describe that the operand is treated as non-null.
- Fixed member completion after nullable suppression expressions such as `x!.`
  and target-typed `default!.`.
- Fixed inlay hint flicker while editing by keeping visible providers stable
  until a debounced refresh can request translated cached hints for pending
  document text or fresh hints from the loaded workspace snapshot.
- Fixed semantic queries for top-level global statements so editor features bind
  through the compiler-owned top-level statement binder instead of throwing.
- Added `RAV9034` for standalone value-producing expressions whose result is
  known to be unused, such as literal/variable unary and binary expressions in
  `unit`-returning bodies. Calls remain exempt.
- Fixed `RAV9033` disposable-object diagnostics to use generic disposable-value
  wording instead of guessing an object name from locals or producer members.
- Fixed hover on `default` expressions so it shows a `default(T)` constant
  expression preview instead of being suppressed as a keyword.
- Fixed `use` declarations so nullable disposable targets such as
  `IDisposable?` are rejected and invalid resources are not registered for
  disposal.
- Fixed inlay hint refreshes for top-level invocations with function arguments
  so the refreshed request does not fail while rebinding global statements.
- Fixed semantic symbol info for callable instance members so hovering or
  analyzing the invoked name in `callback()` returns the member symbol instead
  of the delegate `Invoke` method.
- Fixed document compiler diagnostics so attributes on union declarations are
  validated against the union type instead of synthesized helper methods after
  editor semantic warm-up.
- Fixed local symbol queries so inferred generic constructor initializers such as
  `val values = List<JsonValue>()` return the constructed type instead of an
  incomplete `List<>` symbol.
- Fixed `self.` completion inside instance members and instance extension
  members, restored partial property/event definition-implementation merging,
  and re-enabled fast semantic coverage for positional pattern assignments.
- Fixed attribute diagnostics so `GetDiagnostics()` reports invalid attribute
  targets, duplicate attributes, and non-constant attribute arguments during the
  diagnostic pass instead of depending on prior `GetAttributes()` queries.
- Fixed semantic diagnostics so method-like members, primary constructor
  parameters, indexer parameters, indexer async getters, and constructor
  initializers are reported during `GetDiagnostics()` even when symbol
  declarations were already cached.
- Fixed diagnostic reuse for type declarations so partial-method, sealed
  hierarchy, and static-type storage diagnostics remain available after
  executable binding reuses cached declaration state.
- Fixed duplicate diagnostics when rebinding finalizer declarations and partial
  method definition/implementation counterparts.
- Fixed complete semantic diagnostics so `GetDiagnostics()` collects
  declaration-binder diagnostics instead of taking the document-scoped
  incremental diagnostics path.
- Fixed top-level `Main` entry-point discovery so invalid file-scoped statements
  report `RAV1021` without also synthesizing or selecting a competing
  top-level-program `Main`.
- Fixed completion on cold semantic models so earlier top-level declarations
  initialized from invocations or function expressions contribute their inferred
  types to member lists and completion descriptions.
- Fixed full diagnostics for top-level function attributes and extern
  top-level functions with bodies.
- Fixed qualified generic type lookup in member-access-shaped type expressions
  such as `System.Func<int, string>`.
- Fixed macro-expanded local declarations so documentation-comment lookup uses
  the declarator syntax node instead of a token-only span, avoiding crashes when
  inspecting expanded documents.
- Fixed member completion after `nameof(...)` so the receiver is treated as
  `string` instead of using the named symbol's type.
- Fixed target-typed `default` for reference types so it is treated as a
  nullable null value. Returning or assigning it to a non-nullable reference now
  requires `default!` and reports the existing null-assignment diagnostic when
  omitted.
- Added first-class MSBuild language targets for `.rvnproj` builds. Raven projects
  now build through `dotnet build`, produce SDK-style outputs, and can be consumed
  from C# projects through normal `ProjectReference` when wired to
  `build/Raven.Language.targets`.
- Deprecated legacy `.ravenproj` project files in favor of MSBuild-backed `.rvnproj`
  projects. The CLI now warns when compiling a legacy project file.
- Added `[Receiver]` and `[Receiver<T>]` trailing-block parameters. An
  unparameterized trailing block passed to a one-argument function parameter
  marked with `[Receiver]` can access receiver members directly inside the block;
  `[Receiver<T>]` narrows member lookup to an explicit compatible receiver type.
- Added combined builder/receiver trailing blocks for DSLs such as
  `[Builder<UiBuilder>, Receiver<WindowBuilder>] content: () -> UiNode`. The
  result builder handles block lowering, while the receiver builder exposes the
  component-specific member scope and produces the sub-result through
  `BuildFinalResult(component, receiver)`.
- Added class-only `base` expressions for instance members, enabling explicit
  base-member access and non-virtual base method invocation such as
  `base.OnFrameworkInitializationCompleted()`.
- Added `_` discard parameters for function expressions and parameterized
  trailing blocks. They consume the delegate parameter slot without introducing
  a body-visible name or unused-parameter warning.
- Trailing blocks now bind to the final visible function-typed parameter even
  when earlier optional parameters are omitted with default values, enabling DSL
  APIs such as `StackPanel(spacing: 8.0) { ... }` with
  `content: (() -> UiNode)? = null`.
- Added opt-in diagnostic `RAV9029` for bare member invocations and member accesses whose
  returned value is ignored. Assign the returned value to a target, assign it to `_`, return
  it, or pass it on. The analyzer is disabled by default while it uses whole-analyzer mode.
- Added `--returned-value-handling <default|full|none|info|warning|error>` and
  `--force-returned-value-handling` to configure `RAV9029` from the compiler CLI.
- Added project-file mode configuration for `RAV9029` through `ReturnedValueHandlingMode` /
  `RavenReturnedValueHandlingMode` and `EnableReturnedValueAnalyzer` /
  `RavenEnableReturnedValueAnalyzer`.
- Extended unused-variable analysis to report unused callable parameters as warning
  `RAV9030`, covering methods, `func` statements, constructors, operators, and function
  expressions.
- Added hidden analyzer diagnostic `RAV9031` for unused wildcard namespace imports within
  the lexical scope that declares them, with cleanup support through the redundant-import
  code fix.
- Added analyzer diagnostic `RAV9033` for disposable objects returned from calls or object
  creation that are assigned to ordinary locals or discarded without a `use` declaration or
  direct `Dispose()` call before scope exit.
- Added source-applicable invocation parameter-name inlay hints. Positional arguments now
  display their resolved parameter names, such as `StackPanel(spacing: 8.0)`, while already
  named arguments are left alone. Positional and nominal deconstruction patterns now also
  display inferred element names when the tuple or `Deconstruct` shape provides them.
  Raven inlay hints now have a master VS Code setting plus separate per-kind settings for
  inferred types and name hints.
- Fixed editor diagnostic scheduling so open, edit, and save follow-up passes include
  analyzer diagnostics such as unused locals and parameters, while typing uses a throttled
  document-scoped analyzer pass instead of running full-project analyzers on every edit.
- Fixed Raven.Core metadata union case imports so `import System.Result.*` and
  `import System.Option.*` bring `Ok`, `Error`, `Some`, and `None` into
  unqualified scope even though the PE case types are emitted as standalone
  types.
- Fixed `RAV9012` so inferred target declarations such as `val x = ...` are not
  reported just because the initializer has a nullable type.
- Fixed `RAV9019` so async `Main(args: string[]) -> Task` methods identified as
  application entry points are not reported as unused when a synthesized entry-point
  bridge is used.
- Fixed pattern matching, propagation, and carrier conditional access over
  Raven.Core metadata unions by matching logical case wrappers and constructed
  PE case types by stable metadata identity.
- Unused parameter, method, and property analyzer diagnostics now skip members
  that are required by virtual/override or interface implementation contracts.
- Fixed full-document and focused-range inlay hints for small real-world files
  so target-typed constructor shorthand arguments such as
  `.(1, "Ana", 29, true)` still show source-applicable parameter names.
- Fixed VS Code inlay refresh behavior so Raven edits re-request visible hints
  after the existing debounce, and locally superseded inlay requests no longer
  publish an empty hint set that can make hints flicker off.
- Fixed VS Code project build, run, and debug commands so `.rvnproj` targets use
  the `rvn build` frontend instead of invoking the `rvnc` compiler driver with
  publish-only arguments.
- Split unused local and unused parameter analysis into distinct built-in analyzers while
  keeping `UnusedVariableAnalyzer` as a compatibility disable name, and tightened analyzer
  symbol matching so equivalent lazy-bound symbols are compared with Raven symbol equality
  instead of object identity.
- Renamed the property initialization diagnostic analyzer to
  `UninitializedPropertyAnalyzer`, generalized its wording from auto-properties to
  stored properties, and added `UninitializedFieldAnalyzer` for explicit private fields.
- Constructor declarations now participate in lightweight member signature declaration,
  making symbol-based analyzers see constructor parameters deterministically after edits
  without requiring a prior full body bind.
- Workspace analyzer diagnostics now log cache hits, misses, stores, cancellations,
  failures, and per-analyzer execution failures so editor diagnostic latency can be
  traced without conflating it with foreground semantic requests.
- Analyzer infrastructure now supports Roslyn-style operation actions through
  `RegisterOperationAction`, and the document analyzer driver dispatches them from one
  shared operation traversal. Returned-value and immutable-collection result analyzers
  now use operation actions instead of syntax callbacks that each queried operations.
- Language-server semantic tokens now focus on semantic symbol classifications and
  regex string specialization, leaving keywords, literals, comments, and operators to
  the VS Code TextMate grammar. The grammar now covers ordinary attributes,
  documentation comments, character literals, labels, constructor-like calls, dot
  punctuation, and missing Raven keywords such as `goto`, `yield`, `fixed`, and `new`.

### Changed
- Unused local value diagnostics now say `Value '<name>' is never used.` while unused
  parameters continue to say `Parameter '<name>' is never used.`.
- `TopLevelAttribute` is now generated in the `System.Runtime.CompilerServices`
  namespace, so namespace-member containers are marked with
  `System.Runtime.CompilerServices.TopLevelAttribute`.
- Namespace-level `func` and `const` declarations now bind as namespace-level members emitted into a synthesized `[TopLevel]` `NamespaceMembers` container, and static types marked with `[TopLevel]` promote their static members through namespace lookup/completion. `AllowNamespaceMembers` controls declarations independently from top-level statements, while `AllowNamespaceMemberImports` controls namespace promotion from namespace-member containers.
- Project and single-file compilations now generate a prelude of global imports by default, including common `System` namespaces plus `System.Result.*` and `System.Option.*`; ordinary union cases are no longer introduced unqualified unless imported or referenced with target-typed `.Case` syntax.
- Attached declaration macros targeting types are now valid on union case declarations, matching the compiler's representation of cases as generated case types.
- Records now use the full primary-constructor parameter list as their canonical value shape, including non-public promoted parameters, and record bodies now reject extra instance storage and secondary instance constructors.
- The language server now provides source-applicable inlay hints for inferred local type annotations and inferred function return type annotations, and the VS Code extension can toggle those hints with `raven.inlayHints.inferredTypes.enabled` or `Raven: Toggle Inferred Type Inlay Hints`.
- Language-server document edits now preserve `SourceText` change ranges through incremental sync, fall back to full parsing for whole-document or large paste edits, debounce macro-consumer refreshes, and keep normal typing diagnostics syntax-only so expensive semantic diagnostics wait for open/save.
- Match expression arms now accept direct `return` expressions, aligning them with other expression-oriented value positions while preserving diagnostics for statement `return` inside block-expression arms.
- `for` loop identifier targets now support explicit type annotations such as `for item: int in items`, and inferred type inlay hints are offered for unannotated identifier targets.
- Outer pattern-binding contexts now allow implicit deconstruction captures to carry type annotations without repeating the binding keyword, so forms such as `val (key: string, value: int) = entry` and `val [head: string, ..tail: string[]] = values` parse as typed captures.
- Equality operands now target-type member-binding shorthand such as `value == .Case`, matching pattern shorthand while still allowing `value is .Case` when pattern syntax better communicates intent.
- Raven unions now align their emitted interop surface with the .NET 11 union
  direction by implementing `IUnion`; body-declared Raven case types are recorded
  on the carrier with Raven-owned metadata instead of non-standard system case
  marker attributes.

### Fixed
- String `==` and `!=` now use `System.String` value equality instead of
  reference equality.
- Function expressions inside instance methods now capture unqualified instance
  property receivers correctly.
- Interface-typed receivers now resolve `System.Object` instance members such
  as `GetType`, `ToString`, `Equals`, and `GetHashCode`.
- Function expressions now capture variables assigned through the left side of an
  assignment, including function expressions passed as call arguments, and nested
  function expressions now reuse the owning method closure instead of snapshotting
  stale values.
- Diagnostic binding now follows macro replacement declarations, preventing
  attached property macros from reporting the original property as a duplicate
  member after the replacement property has already been registered.
- Target-typed enum member defaults on external enum parameters and `double`
  default parameter constants now bind and emit without compiler crashes.
- Emitting direct signatures over NuGet `ref/` assembly types now prefers the
  corresponding `lib/` runtime assembly and guards type probing failures,
  preventing external packages such as Avalonia from crashing emit during
  runtime type resolution.
- Metadata base-type resolution now falls back to compilation-level package
  references when a module-local reference walk misses, fixing inherited
  member lookup and reference conversions across package sibling assemblies
  such as Avalonia `Button` to `Interactive`.
- Runtime MethodInfo resolution now handles methods from constructed generic
  package types, fixing emit for calls such as Avalonia `StackPanel.Children.Add`.
- The compiler CLI now copies native NuGet runtime assets for the current
  platform when running or publishing, so packages such as Avalonia can load
  native dependencies like SkiaSharp from the output directory.
- Unused-parameter analysis now treats constructor parameters passed to
  constructor initializers such as `base(value)` as used.
- `MemberCanBeStatic` now recognizes instance callable members invoked through
  bare identifier syntax, avoiding false positives for callback wrapper methods.
- Unused-property analysis now respects interface property implementations.
- Removed builder-method-name exemptions from unused-method analysis so generic
  unused-member diagnostics are not coupled to DSL lowering conventions.
- Incremental executable-owner analysis now treats top-level `func` statements as
  function owners instead of generic global-statement owners, improving editor
  recovery after wrapping top-level statements in `func Main`.
- Semantic invocation queries can now use already-available argument types to
  construct simple generic metadata candidates, avoiding unnecessary body
  rebinding for language-service hovers such as `JsonSerializer.Serialize` /
  `Deserialize<T>` chains.
- Large full-document inlay hint requests now avoid cold expensive binding
  fallbacks, reducing editor request pile-ups while small documents and precise
  range requests can still bind to fill missing hints.
- Full-document inlay hint responses now skip eager tooltip markdown generation,
  keeping initial annotation payloads lighter while focused range requests still
  include richer tooltip content.
- Pattern inlay hints now skip assignment patterns that deconstruct into
  existing variables, while still annotating `val`/`var`/`let` pattern
  declarations and inline pattern bindings.
- The redundant-import quick fix now offers a document-level action to remove all imports already covered by global imports.
- Optional enum parameter defaults now accept target-typed member binding syntax such as `value: ServiceLifetime = .Scoped`.
- Qualified constant-member patterns such as `value is Math.PI` and enum-member patterns such as `value is JsonValueKind.True` now bind and emit as value comparisons instead of type tests.
- Enum conversions now follow C#/CLR rules for explicit enum-to-integral, integral-to-enum, and enum-to-enum conversions, and emitted casts preserve CLR-open enum values that are not declared members.
- Attribute arguments now accept enum constants in qualified and target-typed forms, including enum flag compositions such as `.Class | .Delegate`.
- Type wildcard imports now expose enum members alongside normal static members and constants, and individual enum members can be imported as specific constant imports.
- Delegate declaration attributes now bind to the delegate type, validate against the CLR `delegate` attribute target, and emit to delegate metadata.
- Generated display-class closure frame types now consistently carry `CompilerGeneratedAttribute` metadata.
- Metadata type symbols now preserve declared visibility from referenced assemblies, and delegate declarations now emit CLR delegate metadata with nested placement, `abstract sealed` flags, by-ref parameter shapes, and `unit` `Invoke` returns as `void`.
- Conditional element access such as `values?[index]` now emits correctly for array receivers.
- Line-leading pointer dereference assignments such as `*ptr = value` now parse as new statements after expression statements instead of being treated as multiplication continuations.
- Semantic symbol queries for user-defined unary and binary operator expressions now return the selected operator method instead of rebinding the expression out of scope.
- Mixed nullable equality checks with user-defined equality operators no longer recurse through target-type lookup.
- `GetDeclaredSymbol` on field declarators now returns the declared field instead of routing through local-variable binding.
- `GetDeclaredSymbol` on function-statement parameters now returns the method parameter symbol, and member-access completion can resolve parameter receivers without a prior bind.
- `GetDeclaredSymbol` on async methods with annotated `Task<T>` return types now completes the method signature before returning the symbol, avoiding stale provisional `Task` skeletons.
- Early method signature symbols now mark `ref` and `out` parameters as mutable, matching fully bound parameter symbols.
- Field-targeted attributes on auto-properties are now attributed to the synthesized backing field rather than validated against the property symbol.
- Expression-backed value patterns such as `person is { Name: name }` now compare against the runtime value of `name` even when `name` is a parameter or local rather than a compile-time constant.

## 2026-05-09

### Changed
- `RavenUnionJsonConverter` has been renamed to `RavenTaggedUnionJsonConverter` to make its tagged JSON shape explicit.
- `RavenTaggedUnionJsonConverter<TUnion>` now writes direct parenthesized union members such as scalar values and arrays under a tagged `value` payload, preserving existing flattened output for body-form cases while allowing `JsonValue[]` members to serialize.
- Added a dedicated `json-modeling-playground` sample that models JSON structure with records and unions, using both built-in Raven.Core and custom JSON converters.
- Collection literals target-typed as a union now use the single collection-shaped union member when one exists, so nested values such as `JsonValue[]` can be inferred inside `JsonValue` dictionaries.
- Language-server open and save events now schedule a deferred full diagnostic pass after the immediate syntax pass, so analyzer diagnostics appear without requiring a document edit and stale analyzer diagnostics can be cleared after saving.
- Language-server semantic tokens now skip unmapped classifications instead of emitting default keyword tokens, and classify local declaration/designation identifiers from syntax so open-document tuple deconstruction edits keep correct spans and token types.
- Semantic declared-symbol lookup for pattern declaration assignments now binds the owning statement before fallback synthesis, so hovering a tuple-deconstruction declaration such as `val (no, _) = Get()` reports the same element type as later references.
- Language-server tuple type hovers now present the underlying `ValueTuple<...>` shape with its implemented interfaces, while tuple element type hovers resolve to the individual element types for both named and unnamed tuple syntax.

## 2026-05-08

### Changed
- Attached property macros that replace their target declaration with syntax derived from the original property now reuse the effective declaration symbol, preventing false duplicate-member diagnostics while preserving generated accessors.
- The language server now ignores IDE build/debug artifact folders such as `.raven-build` and `.debug` when deciding whether watched file changes should reload the workspace, so compiling from the editor does not disturb open-document semantic state.

## 2026-05-07

### Changed
- Target-typed constructor binding now supports `.(...)`, allowing assignments, arguments, and collection elements with a known target type to construct that type without repeating its name.

## 2026-05-04

### Changed
- Runtime-async entry-point bridges targeting .NET 11 now call `System.Runtime.CompilerServices.AsyncHelpers.HandleAsyncEntryPoint(...)` for `Task` and `Task<int>` `Main` methods instead of hand-emitting awaiter blocking, while Raven-specific `Result<..., ...>` entry points keep their result-mapping bridge.
- `Raven.Core` now treats each target-specific `bin/<Configuration>/<TargetFramework>/Raven.Core.dll` as an incremental build output, so it is regenerated only when the Raven source list or sources change, or when the target DLL is missing.
- Standard union type syntax is back: `T1 | T2` now parses as a type annotation
  and binds to `System.Union<T1, T2>` from `Raven.Core`, with arities two
  through five.
- `$identifier` string interpolation shorthand now preserves the identifier width even for keyword-shaped names, preventing subsequent syntax and editor spans from drifting while binding can still diagnose unresolved names.
- `Option<T>` JSON serialization now maps `.Some(value)` directly to the payload JSON and `.None` to `null`, matching JSON's native nullable-property shape. `Result<T, E>` keeps its tagged converter shape.
- Constant field emission now supports narrow and unsigned primitive constants, fixing metadata enum members with byte-backed values such as `JsonValueKind.Null`.

## 2026-05-03

### Changed
- Trailing blocks now support an optional parameter clause before the body, such as `GET("/{id:int}") { id => ... }` or `Combine { (left, right) => ... }`, and use the declared arity during overload resolution.
- Target-typed union case construction now works in constructor arguments even when overloads have same-arity parameters, so nested calls such as `Theme(None)` and `Theme(.None)` bind against an `Option<T>` parameter without requiring `Option<T>.None`.
- The language server now ignores generated, package/cache, build output, and temporary probe directories when discovering projects or reacting to watched-file changes, reducing full workspace reload storms in VS Code.
- Semantic queries over brace trailing blocks now bind the trailing block expression instead of throwing, so hover and related editor features remain stable when the cursor lands inside that syntax.
- VS Code syntax highlighting and language-server semantic tokens now classify call targets inside trailing-block DSLs consistently, including uppercase extension-style calls and constructor-like calls such as `GET("/") { ... }`.
- Generic type construction can now infer type arguments from explicit function-expression parameters even when a same-named non-generic type exists, enabling DSL shapes such as `GET("/{id:int}", func (id: int) => ...)` to select `GET<int>` when the non-generic constructor is not applicable.
- Repeated trailing-block calls in the same scope now emit distinct lambda bodies, including builder-rewritten trailing blocks used by lightweight DSLs.

## 2026-05-02

### Changed
- `Raven.Core` now includes the generic `RavenTaggedUnionJsonConverterFactory`/`RavenTaggedUnionJsonConverter<TUnion>` implementation for opt-in JSON serialization of ordinary Raven unions, while `Option<T>` and `Result<T, E>` keep their specialized JSON converters.
- Generic Raven union JSON serialization now supports a configurable case discriminator property. `"$case"` remains the default, and `[RavenTaggedUnionJsonConverter("kind")]` can be used when a domain-specific property name fits better.

## 2026-05-01

### Changed
- Overload resolution now target-types collection literal arguments against array-shaped parameters when overload candidates disagree on the parameter type, so calls such as `Activator.CreateInstance(type, [value])` bind to the `object?[]` overload instead of falling back to an inferred immutable list.
- Trailing blocks can now receive implicit closure parameters from the selected final function parameter. Parameters are available as Swift-style `$0`, `$1`, etc., and `it` aliases the first lambda parameter.

## 2026-04-30

### Changed
- Brace trailers now bind as Swift-like trailing closure call syntax. `callee(args) { ... }` appends a zero-argument closure as the final argument, and `callee { ... }` is accepted when overload resolution can bind that trailing closure.
- Trailing closure parameters annotated with `[Builder<T>]` now activate builder-block binding for expression components and `if`/`else` composition through Swift-like builder methods such as `BuildExpression`, `BuildBlock`, `BuildOptional`, `BuildEither`, and `BuildFinalResult`.
- `TrailingBlockExpressionSyntax` now wraps a normal block body, so statements inside trailing blocks are ordinary Raven statements instead of initializer-style entries.

Impact:
- `Type { ... }` is no longer an initializer-like DSL placeholder. It is valid only when a function, method, delegate invocation, or constructor accepts the final closure argument; object initialization remains `Type with { ... }`.

## 2026-04-24

### Changed
- `while` statements now support the same outer pattern-binding form as `if`, allowing loops such as `while val pattern = expr { ... }` where captured pattern locals are available inside the loop body.
- Object initialization can now use the `Type with { ... }` form. The compiler binds this through the existing object-initializer path, so `init`, `required`, compound assignment, and event subscription semantics are preserved while brace trailers remain available for future DSL work.
- Brace trailers are now represented in the syntax tree as `TrailingBlockExpression` nodes with `TrailingBlockEntry` children instead of object-initializer syntax nodes, matching their role as the future DSL block surface.
- Brace trailers no longer bind as object initializers. They now report a dedicated trailing-DSL diagnostic until DSL binding support is introduced.
- The language docs and reference spec now describe the current union-body model more directly: body-form unions use `case` declarations inside an ordinary member body, may contain authored members beside cases, may be declared `partial`, reserve `Value`/`HasValue`, and follow record-like `ToString()` override behavior while still rejecting authored union equality/hash special members.
- The compiler diagnostics reference now includes the union-specific reserved-name and unsupported-special-member diagnostics `RAV2111` and `RAV2112`.
- Language-server semantic tokens now recognize string arguments passed to parameters annotated with `System.Diagnostics.CodeAnalysis.StringSyntaxAttribute.Regex` and classify those literals as `regexp`.
- Attribute binding and emission now route `[module: ...]` attributes to the module symbol and `[field: ...]` attributes on auto-properties to the synthesized backing field.

Impact:
- The written language reference now matches the compiler and `Raven.Core` surface more closely for modern unions such as `Option<T>` and `Result<T, E>`.
- Editors can apply regex-aware highlighting to Raven string literals when APIs use the standard .NET string-syntax annotation.
- Module-level metadata and backing-field-specific property annotations now round-trip through symbols and emitted assemblies.

## 2026-04-19

### Changed
- Union body declarations now require the `case` keyword for each declared case, and the parser preserves that keyword in the syntax tree for nested union case clauses.
- Samples, language docs, and compiler-facing symbol displays now reflect the prefixed declaration form, including member-keyword formatting for nested union case types.

Impact:
- Union declarations now read as `union Result<T> { case Ok(value: T) case Error(error: E) }`, which gives nested case declarations an explicit syntactic marker ahead of larger union-surface changes.
- Tools and diagnostics that request member keywords now identify nested union case types as `case` members instead of displaying them like ordinary nested types.

## 2026-04-18

### Changed
- Top-level binder creation no longer eagerly binds global statements during root-binder setup. Raven now finishes source declaration/member registration across the compilation before top-level statements are bound, which removes file-order sensitivity for top-level code that touches members declared in other source files.
- Match-expression arms now tolerate the arm expression starting on the line after `=>`, which fixes recovery/binding failures for multiline union matches such as JSON serialization helpers.

Impact:
- Multi-file Raven projects no longer spuriously report missing members like `RAV0103` / `RAV0117` just because a top-level statement bound before another file had registered its members.
- Newline-styled `match` arms bind the same way as single-line arms, which makes editor diagnostics and sample projects much less brittle around multiline union handling code.

## 2026-04-08

### Changed
- Deconstruction patterns now support named elements for `Deconstruct`-backed shapes in both matching and declaration/assignment forms. Raven accepts forms such as `Person(Items: val items, Name: val name, Age: 42)` and `val (Items: items, Name: name, Age: age) = person`, binds named elements by `Deconstruct` parameter name in any order, and now reports `RAV1602` when a supplied deconstruction name does not exist on the target shape.
- Union carriers now expose a conventional union-root `Value` property, and `union struct` carriers reserve discriminator `0` as an uninitialized/default state so `default(U).Value` is `null` until a real case is assigned.
- `Raven.Core` now declares `Option<T>` and `Result<T, E>` as `union class` carriers instead of `union struct`, removing the implicit default/uninitialized state from the standard library’s primary algebraic carriers.
- Synthesized union `Value` now follows the carrier nullability contract more closely: `union struct` exposes `Value: object?`, ordinary class carriers expose `Value: object`, and class carriers with nullable member payloads expose `Value: object?`.
- Synthesized union carriers now also expose `HasValue`, allowing callers to distinguish default/uninitialized `union struct` values from active cases even when nullable annotations are not observed by consuming C# code.
- Statement-form `if`, `if val`, `while`, and `for` bodies can now be written without braces when the body statement starts on the next line. Raven now rejects same-line non-block forms such as `if flag return`, while still allowing block bodies and `else if` chaining on one line.
- Parenthesized union declarations now use `|` between member types instead of `,`, and compiler-facing displays such as symbol formatting, hover text, signature help, samples, and spec examples now reflect the bar-separated form consistently.
- Async iterators now support C#-style enumeration cancellation. `CancellationToken` parameters marked with `[EnumeratorCancellation]` receive the token passed to `GetAsyncEnumerator(...)`, Raven warns when async iterators declare `CancellationToken` parameters without marking one, and parenthesized async lambdas accept the inline parameter-attribute form `async ([EnumeratorCancellation] token: CancellationToken) => ...`.
- Iterator statements now accept the shorthand `yield expression` in addition to `yield return expression`. Both spellings lower identically, while `yield break` remains the early-termination form.

Impact:
- Raven unions now align more closely with the emerging .NET/C# union contract: tooling and runtime consumers can inspect the active carrier payload through `Value`, while defaulted struct unions no longer masquerade as the first declared case.
- `Option` and `Result` now model only their authored case sets in ordinary use, instead of also carrying a silent struct-default state that callers had to treat as an extra runtime possibility.
- Control-flow statements read more naturally in Raven’s newline-sensitive style without reopening the same-line ambiguity that previously made single-statement bodies look like adjacent tokens instead of a structured body.
- Parenthesized unions now align their declaration syntax with Raven’s broader union-type notation, so authored code and tooling output present the same shape for unions like `union Payment(Cash | Card)`.
- Async streaming code now follows the same cancellation model as C# async iterators, including Minimal API-style handlers that expose the request cancellation token through an attributed lambda parameter.
- Iterator code can now use the shorter `yield value` spelling without changing semantics, which better matches the fact that iterator elements are produced rather than returned from the method.

## 2026-04-05

### Changed
- Collection expressions now continue to honor builder-backed target types such as `ImmutableArray<T>` in ordinary assignments, expression-bodied returns, and object-initializer property assignments. Non-empty `[...]` still reject non-collection targets, but they no longer fall back to `ImmutableList<T>` when the target is a supported builder-backed collection.

Impact:
- Samples and APIs that expose `ImmutableArray<T>` regain target-typed `[]` behavior, including macro expansion results and object-initializer assignments, while the earlier overload-resolution fix still preserves the intended `Cannot convert from 'ImmutableList<T>' to 'T'` diagnostic for non-collection targets.

## 2026-04-04

### Changed
- The Raven VS Code extension now supports `raven.sdkPath`, an SDK-root override that lets one extension installation target different Raven toolset builds by resolving `Raven.LanguageServer.dll`, `rvn.dll`, and related assemblies from a chosen SDK directory.
- Workspace-built language servers launched by the VS Code extension are now staged into an isolated extension-owned directory but keep the repository root as their working directory, so repo-relative assets such as `Raven.Core.dll` still resolve without leaving the live workspace binaries locked.
- The VS Code extension now restarts the Raven language client when workspace folders change in the same session, so diagnostics and project loading re-root correctly after switching between sample folders.

Impact:
- Developers can validate multiple Raven SDK builds or packaged toolsets against the same VS Code extension without rebuilding or retargeting the extension itself.
- Using the editor no longer competes as aggressively with local Raven builds, while project-backed diagnostics like `HelloWorld` still resolve `Raven.Core` and other repo-relative assets correctly.
- Opening a different Raven workspace in the same VS Code session no longer leaves the language server pinned to stale project roots.

## 2026-04-02

### Changed
- Overload resolution now respects `System.Runtime.CompilerServices.OverloadResolutionPriorityAttribute` on applicable methods, including methods imported from referenced assemblies. Higher-priority candidates are kept before Raven runs its usual specificity comparison.
- Function and block bodies can now declare local `class`, `struct`, `record`, and `enum` helper types. These declarations are block-scoped in source and emitted as compiler-mangled nested types under the enclosing containing type.
- Imported extension members are now classified per member instead of per container. Classic extension methods continue to use `IsExtensionMethod`, while Raven/C#-style static extension members bind through extension-receiver metadata even when they live in mixed extension containers. Generic metadata extension methods now recover method type parameters correctly during PE import.
- Source classic extension methods declared with `static` members plus `ExtensionAttribute` now remain discoverable during same-compilation binding and through `CompilationReference` imports. Raven no longer caches `IsExtensionMethod = false` just because the method symbol was observed before its parameter symbols were assigned.
- `Raven.Core` parse errors now use a stricter `IError` contract: `Message` is required, `Cause` remains optional, and `IError.WithMessage(...)` now preserves the original error as the wrapped cause instead of constructing an invalid `ContextError`.
- `Raven.Core` now exposes generic `ContextError<TError>` and a typed `WithMessage(...)` wrapper, so Raven code can retain the concrete wrapped error type while still surfacing the shared `IError` contract. When callers only have `IError`, the erased wrapper shape is `ContextError<IError>`.
- `Result<T, E>` now also supports `WithMessage(...)` when `E : IError`, projecting only the error channel to `ContextError<E>` instead of wrapping the entire result carrier.
- Imported metadata types now compute `AllInterfaces` transitively from declared interfaces and base types instead of relying on reflection’s flattened view. This restores generic constraint checks like `E : IError` for metadata-backed types such as `ParseIntError` implementing `IParseError : IError`.
- Source explicit interface implementations now bind correctly for methods and properties because source interface members are registered before classes that implement them, including nested interface declarations. This also unlocks explicit interface property implementations such as `val IError.Cause`.
- Generic methods that lower captured lambdas now emit generic display classes when they need the enclosing method's type parameters. This fixes runtime `BadImageFormatException` failures in patterns such as `Result<T, E>.WithMessage(...)` implemented via `MapError(error => error.WithMessage(message))`.

Impact:
- Raven now matches C#’s overload-priority behavior for APIs that intentionally hide more specific overloads behind `OverloadResolutionPriorityAttribute`, which improves interop with modern .NET libraries and C#-authored metadata.
- Helper types can now live next to the code that uses them without being promoted to outer type scope, while keeping runtime metadata isolated behind compiler-generated nesting names.
- Mixed extension containers in referenced assemblies now interoperate more like .NET/C#: `int.parse(...)` binds again as a static extension member, while classic generic extension methods like `OptionExtensions.UnwrapOr<T>` continue to import as extension methods instead of degrading to unreadable metadata signatures.
- Classic C#-style source extension methods are stable again across both direct source binding and referenced-compilation imports, which restores samples and semantic tests that rely on `static class` + `[ExtensionAttribute]` interop semantics.
- Parse-oriented Raven APIs now expose a more coherent error surface to both Raven code and .NET consumers: every `IError` has a meaningful message, wrapping keeps provenance through `Cause`, and `Parse.rav` no longer relies on an invalid constructor call during core emission.
- Error-wrapping code no longer has to choose between provenance and static type information: callers can use `ContextError<TError>.Cause` when they want the concrete wrapped error, or treat the wrapper as plain `IError` through the explicit interface `Cause`.
- Result pipelines can now add context at the right abstraction level: `int.parse(text).WithMessage("...")` keeps the carrier as `Result<T, ...>` and only enriches the error payload.
- Metadata-backed generic constraints now see transitive interface implementations consistently, so extension members like `Result<T, E>.WithMessage(...) where E : IError` bind correctly from `Raven.Core.dll` and other referenced assemblies.
- Raven can now express .NET-style explicit interface members in source without spurious `RAV0315` failures, which makes contracts like `IError.Cause` compose cleanly with typed overload properties on the same type.
- Captured-lambda codegen is now stable for generic helper methods that flow constrained type parameters through higher-order functions, so error-channel projection helpers like `WithMessage` no longer compile successfully and then fail at runtime with invalid IL.

## 2026-04-01

### Added

- Added the standard `timer! { statements }` statement macro, including
  hygienic `Stopwatch` expansion, a release-code warning, and a runnable sample
  project. Its expansion is implemented in Raven inside `Raven.Macros`, making
  it an initial dogfooding case for moving standard macro behavior out of
  compiler-owned C# helpers.
- `Raven.Core` now defines `System.IParseError`, `System.ParseIntError`, `System.IntErrorKind`, and lowercase `int.parse(...)` static extension helpers that return `Result<int, ParseIntError>` instead of throwing for null, empty, format, and overflow failures.

Impact:
- Raven code can now use `int.parse("42")` and propagate parse failures through `Result` pipelines with `?`, avoiding direct dependency on CLR exceptions at the call site.

## 2026-03-28

### Changed
- `catch` clauses now reuse Raven’s pattern syntax instead of a bespoke `catch(Type name)` declaration form. Raven accepts preferred forms like `catch FormatException ex` and still parses parenthesized patterns such as `catch (FormatException ex)` for grouping and forward compatibility.
- Sealed hierarchies now include interfaces: Raven accepts `sealed interface` declarations, allows optional `permits` clauses on interfaces, and enforces the closed set across direct implementors and subinterfaces.
- Nested type declarations inside interfaces now participate in sealed-hierarchy modeling, so interface-scoped case-like records/classes can be used as direct sealed-interface members.
- Nested direct cases inside generic sealed hierarchies no longer capture outer type parameters at runtime. They now behave like algebraic-data-type cases, which fixes invalid CLR generic nesting and runtime failures such as `BadImageFormatException` when constructing generic sealed-interface cases.
- Sealed hierarchy signatures and hover now print `sealed` for sealed classes and interfaces, bare generic sealed roots are diagnosed consistently in storage-type positions, and target-typed `.Case(...)` patterns now bind for nested sealed-hierarchy direct cases when the scrutinee already determines the sealed root.
- Method generic `where` clauses are now initialized consistently for member methods as well as local functions, which fixes constrained generic math scenarios such as `where T : INumber<T>` inside sealed-hierarchy evaluators and other generic member bodies.
- Built-in binary operator binding now follows a fuller predefined numeric-promotion model, so `float`, `uint`, `ulong`, `short`, `ushort`, and `sbyte` participate consistently instead of only `int`/`long`/`double`/`decimal` plus a few ad hoc promoted cases.
- Unused-variable analysis now treats interpolated-string identifier reads as real local usage and falls back to binder-based local lookup when symbol lookup does not report the local directly, which fixes false positives such as `val content = ...; return "submitted: $content"`.
- `typeof` over open generic source types now emits the generic type definition token instead of an invalid placeholder-instantiated runtime type, which fixes runtime failures in scenarios like `typeof(Result<,>)` inside JSON converter factories.
- The file-local type modifier is now spelled `fileprivate` instead of `filescope`, aligning the surface syntax with its accessibility semantics and Swift-style precedent.

Impact:
- Exception handling syntax now aligns more closely with the rest of Raven’s pattern surface, reducing one-off grammar and leaving room for future richer catch-pattern work.
- Raven can model Java/Kotlin-style sealed interface families directly, including patterns where the direct cases live inside the interface declaration.
- Exhaustiveness and hierarchy validation now treat sealed interfaces consistently with sealed classes and record classes.
- Generic sealed hierarchies can now use nested case declarations without forcing CLR-style outer generic qualification such as `Expr<float>.Case`, which better supports ADT and future GADT-style modeling.
- Sealed-hierarchy direct cases are now documented and implemented as full named types whose nesting is optional source organization, while the nested form still supports `Expr.Case(...)` construction and target-typed `.Case(...)` patterns.
- Generic member methods now honor their declared `where` constraints during body binding, so generic math interfaces like `INumber<T>` can drive operator binding in normal member methods and generic sealed-hierarchy evaluators.
- Numeric expressions across Raven’s predefined types now behave much more uniformly, including float arithmetic/order comparisons and the unsigned/small-integral families.
- Interpolated strings no longer trigger bogus `RAV9027` warnings for locals that are only read inside `$name` / `${expr}` segments, including project-based app samples and async handler code.
- Project-based apps and Raven.Core JSON converters no longer fail with `BadImageFormatException` just from inspecting `Result<...>` / other open generic source types via `typeof`.
- Source code, tests, specs, and editor grammar should now use `fileprivate` for file-local type-like declarations and extensions.

## 2026-03-26

### Changed
- Synthesized union `ToString()` bodies now quote generic string and char payloads on the bound-body path, so parenthesized generic unions print values like `Either<Int32, String>("invoice")` and `Either<Char, String>('x')` instead of emitting raw unquoted payload text.
- Hover text for extension members now identifies them as extension methods/properties and shows the qualified declaring extension container instead of collapsing them into an ordinary containing type display.

Impact:
- Generic union `ToString()` output is now consistent with other quoted literal-style displays for string and char payloads, especially on synthesized carrier formatting paths.
- Extension APIs are easier to distinguish from ordinary instance members during hover in VS Code, especially when users need to see which extension declaration contributes a member.
- Hover now makes it clear which extension declaration contributes a member when multiple similarly named members are in scope.

## 2026-03-25

### Changed
- Raven unions now explicitly use one runtime model: a carrier plus independent case types. Body-form unions continue to synthesize case types, but those case types no longer form an inheritance hierarchy with the union root.
- Union construction, matching, propagation, and conditional-access lowering now consistently target carrier semantics, with `TryGetValue(out CaseType)` and pattern matching as the extraction surface.
- Compiler naming and docs continue the move away from the old “discriminated union” terminology toward the simpler `union` / `union case` vocabulary where possible.

Impact:
- `union` now has a clearer contract: it describes a closed carrier type rather than an inheritance-oriented object model.
- Users who want OOP subtype semantics should prefer Raven sealed hierarchies, while unions remain the right tool for closed carrier-style data modeling and Result/Option-style APIs.

## 2026-03-24

### Changed
- Declaration-oriented separated lists now accept newline-delimited separators in more places, including enum member lists, parameter lists, type-parameter lists, and type-argument lists. The syntax tree preserves explicit separator tokens when present, uses `SyntaxKind.None` for valid newline-delimited boundaries, and recovers same-line omissions with missing expected separator tokens.
- Enum member lists now also accept `;` as an explicit separator alongside `,`, while keeping comma as the canonical recovery separator when an explicit same-line separator is missing.
- Enum member lists now also diagnose mixed explicit separator kinds within the same declaration, so `,`/`;` style stays internally consistent while newline-delimited implicit boundaries remain neutral.
- Added warning `RAV9028` for unnecessary trailing separators in ordinary comma-delimited separated lists with closing delimiters. The warning only applies to real explicit trailing separator tokens and does not fire for newline-delimited implicit boundaries or enum member lists.
- Newlines are now modeled strictly as trivia in the syntax tree. Implicit statement and declaration termination uses surrounding end-of-line trivia together with `SyntaxKind.None` terminator/separator slots instead of any dedicated newline token.
- Imported .NET nullability now preserves ordinary nullable reference annotations such as `object.Equals(object?)`, `object.ToString() -> string?`, and `Console.ReadLine() -> string?`, while generic type-parameter positions only become nullable when metadata carries explicit `NullableAttribute` flags. This restores metadata-backed conversions like `string? -> Option<string>` without regressing LINQ and collection APIs that use plain `T`.
- Record value-member synthesis and record `with` expressions now work again under the imported-nullability model, because synthesized record support can once more see the expected nullable `object` members from metadata.
- Property patterns and nominal deconstruction patterns now treat nullable scrutinees such as `object?` as valid runtime-test inputs when the underlying non-nullable type can participate in the pattern. This fixes cases like `if candidate is Shipment { ... }` and `if x is Foo(...)` where the input was nullable only because of flow/state, not because the pattern itself was invalid.
- Patterns that introduce bindings now support nested `when` guards inside the pattern itself. This works in statement-form conditional binding, `for` pattern targets, and collection-comprehension pattern targets, so forms like `for val (id, amount when > 100) in orders` and `if val (id, name when name.Length > 5) = customer { ... }` bind the value and then apply either a secondary pattern guard or a boolean guard expression in the bound-local scope.
- Match exhaustiveness now treats pure deconstruction inside discriminated-union case payload patterns the same as direct payload binding when the deconstruction is total. In particular, extension-based `Deconstruct` patterns such as `.Error((val message))` no longer force a redundant `_` arm just to satisfy exhaustiveness.
- Syntax highlighting now treats `default`, type-parameter variance keywords (`in`/`out` in generic parameter lists), and conversion-operator keywords (`implicit`/`explicit`) as first-class keyword/modifier scopes in the editor grammar, and focused semantic/highlighter tests lock that coverage in.
- Static framework and user-defined types now follow normal .NET storage rules during binding. Raven reports `RAV2810` when a static type is used for a local, field, property, indexer, or parameter type instead of silently accepting declarations such as `val file: File`.

Impact:
- Deconstruction code can now keep the matched value in scope while still filtering on that same value, instead of forcing users to choose between pattern-only matching (`> 100`) and a named binding (`amount`).
- Result-style matches can now use payload deconstruction directly inside a case arm without losing redundant-catch-all warnings or adding placeholder fallback arms.
- Editor coloring for generic variance, conversion operators, and `default` literals is now more consistent across themes that did not visibly style the generic operator-word scope.
- Static types now behave more like they do in C# at declaration sites, so invalid storage declarations fail early with a targeted diagnostic instead of surfacing later binder or emit noise.

## 2026-03-20

### Added
- Raven now supports F#-style scoped pinning through `use ptr = fixed &expr` in unsafe contexts. The `fixed` initializer yields a native pointer, requires explicit address-taking with `&`, and releases the pin automatically when the `use` scope exits.
- `use` declarations now also support an explicit nested-scope form, `use value = expr in { ... }`, which is equivalent to a nested block starting with the `use` declaration and avoids ambiguity with object initializer braces.
- The macro spec and focused tests now explicitly define how attached declaration macros compose when multiple macros target the same declaration and when both a parent declaration and its members use macros.
- Collection comprehensions now accept pattern targets, including deconstruction patterns, so forms like `[for val (key, value) in pairs => ...]` and `[for val (2, name) in people => name]` behave consistently with `for` statements.

### Changed
- Attached declaration macros are now documented as a source-ordered same-target pipeline: each macro sees both the original authored declaration and the current pre-application declaration, replacement results feed later macros on that declaration, introduced members are integrated first, the last replacement wins for the declaration itself, and peer declarations are integrated afterward.
- Result propagation lowering and block-expression codegen are now more robust in composed expression contexts. Propagated expressions used inside invocation/object-creation arguments are lowered through temporaries before emission, nested propagate nodes are rewritten consistently, exception-to-error rewriting only synthesizes a catch path when an actual `Exception` can convert into the enclosing error payload, and discard-context block expressions no longer leak `Unit` values onto the evaluation stack.

Impact:
- Managed storage can now be pinned without introducing a separate C#-style `fixed (...) { ... }` statement, so pinning composes with Raven’s existing `use` lifetime model and keeps address selection explicit.
- Resource lifetimes can now be narrowed inline without relying on extra surrounding braces, while object-initializer forms such as `use obj = Foo { Value = 2 } in { ... }` remain syntactically clear.
- Macro authors now have a stable, documented composition model to target, including explicit access to both authored syntax and composed same-target syntax, while IDE expansion views still show the full declaration result after all attached macros have run.
- Comprehensions can now reuse Raven’s existing pattern/deconstruction surface directly in collection-building code instead of forcing tuple/item access inside the selector.
- Raven code that combines `?` propagation with method arguments, generic calls, and lowered block expressions now emits valid IL and runs correctly instead of failing with `InvalidProgramException` or stack-shape bugs in mixed lowering/codegen paths.

## 2026-03-19

### Changed
- Nullable conditional member access now supports statement-form assignment. Raven accepts `x?.Name = value` and compound forms like `x?.Name += delta`, evaluates the receiver once, and skips the write when the receiver is `null`.
- Collection literals now have a clear split between general collection expressions and explicit arrays. Plain `[...]` remains the general collection form, defaulting to `ImmutableList<T>` in untyped contexts and `List<T>` when prefixed with `!`, while explicit arrays now use `[| ... |]`.
- Target typing still governs how `[...]` binds in typed contexts, so existing assignments such as `int[] = [1, 2, 3]`, `ImmutableArray<int> = [1, 2, 3]`, and `List<int> = [1, 2, 3]` continue to work without extra syntax.
- Collection expressions now also support dictionary-shaped literals. In addition to `key: value` entries, dictionary literals can now spread other dictionary-compatible sources with `...expr`, use single-entry spread syntax like `...key: value`, and build entries through dictionary comprehensions such as `[for item in items => item.Name: item.Value]`. Targetless forms follow the same immutable-by-default rule as list literals: bare forms infer `ImmutableDictionary<TKey, TValue>` and `!` forms infer `Dictionary<TKey, TValue>`.
- Pattern matching and deconstruction now support keyed dictionary forms. Raven can match dictionary-compatible values with patterns like `["a": val first, "b": 2]`, and declaration/assignment deconstruction now supports keyed extraction such as `val ["a": first, "b": second] = values`.
- Sequence-pattern slice captures now preserve concrete collection families when the scrutinee has one. Rest and fixed-segment captures over `List<T>`, `ImmutableList<T>`, and `ImmutableArray<T>` now bind back to those same collection types instead of degrading to `T[]`, while strings and arrays keep their existing slice behavior.
- Array support is now more stable across jagged and multidimensional CLR shapes. Jagged arrays continue to work through nested one-dimensional arrays, multidimensional array indexing/assignment now binds and emits correctly, and internal CLR type normalization no longer collapses multidimensional array metadata to `T[]`. Collection/array literal syntax remains intentionally single-dimensional, so explicit multidimensional array construction still goes through runtime APIs such as `System.Array.CreateInstance(...)`.
- Statement-form conditional pattern binding is now explicitly documented and test-covered for property patterns, so forms like `if val Person { Name: "Ada", Age: age } = value { ... }` are treated as part of the normal general-pattern surface rather than as an undocumented side effect of the shared binder path.

Impact:
- Raven code can now express common null-guarded property/field updates without spelling an explicit `if receiver != null` block, while compound assignments preserve the usual single-evaluation guarantee for the left-hand side.
- Raven local code now reads more consistently: `[...]` stays list-oriented unless target-typed otherwise, while `[| ... |]` carries explicit array intent through spreads and other composed expressions.
- Raven collection literals can now describe both list-like and dictionary-like construction without introducing a separate keyword or constructor-style syntax.
- Destructuring and pattern matching over immutable collections are now more predictable because captured slices keep the same collection semantics as the source value instead of silently changing APIs and mutability characteristics.
- Keyed lookup scenarios can now stay in Raven’s existing pattern/deconstruction syntax instead of dropping to manual `ContainsKey` / indexer code for dictionaries.
- Existing array code is more predictable: nested array literals keep working for jagged arrays, multidimensional interop no longer loses rank information in emitted metadata, and unsupported multidimensional literals now fail at analysis time instead of reaching broken codegen.

## 2026-03-18

### Added
- `SemanticModel.GetExpandedRoot()` and `Document.GetExpandedSyntaxRootAsync()` now expose an incremental expanded-document view that rewrites attached declaration macros and invocable macros into a single syntax root for tooling and debugging.
- Raven now supports a `fileprivate` modifier on type-like declarations. File-scoped declarations bind only within the declaring source file, file-scoped partial types must stay in one file, and emitted type/container metadata names are mangled so file-local helpers do not publish a stable CLR-facing name.

### Changed
- `rvn` now supports `--dump-macros [original|expanded|both][:plain|pretty[:no-diagnostics]]` so a single-file compile can show the pre-expansion source beside the currently expanded macro view, either as raw text or highlighted output.
- `.debug` compiler captures now also include per-document macro original/expanded source snapshots, including a plain text highlighted dump for the expanded view.
- Macro language-service support now treats macro names as first-class completion sites: `#[...]` offers attached macro names, `name!(...)` offers invocable macro names before the call is complete, and macro hovers include kind/target/argument hints alongside the existing expansion preview.

Impact:
- Macro debugging from the CLI no longer requires manually inspecting per-node expansion results just to compare authored source with the compiler’s current expansion output.
- Tooling and tests can request one expanded syntax root directly instead of reconstructing document-level macro output ad hoc.
- The ReactiveMacros-style editing loop is more discoverable because authors now get completion at the macro invocation site and immediate hover guidance about what a macro applies to before expanding it.

## 2026-03-17

### Changed
- Partial nominal types now behave consistently across classes, structs, records, and interfaces. Matching partial declarations merge into one type symbol, interface parts can contribute members across files, and conflicting accessibility/type-parameter shapes now report dedicated diagnostics instead of silently taking whichever declaration bound first.
- Partial methods, partial properties, and partial events are now supported inside partial nominal types. Raven accepts declaration/implementation pairs, merges them into a single symbol, and reports dedicated diagnostics when either side of the pair is missing or when a property/event implementation is left as auto/field-like syntax.

Impact:
- Multi-file type organization is now more predictable because partial-type compatibility is checked explicitly instead of depending on declaration order.
- Library authors can now split method/property/event contracts from their implementations in the same way they already split types, while still getting clear compiler feedback when a partial-member pair is incomplete.

## 2026-03-16

### Changed
- Collection expressions now reserve `...` for general spread segments and treat bare range elements such as `[1..3]`, `[1, 3..4, 9]`, and `[1..<4]` as inline sequence expansion. Constant-bounds range elements also participate in fixed-length array inference for targetless literals, including constant endpoints like `const MAX_VALUE = 10; [3..MAX_VALUE]`. This also fixes exclusive upper-bound handling for range-backed collection comprehensions so `..<` stops before the upper endpoint consistently.
- Raven now supports single-dimensional fixed-length array types written as `T[N]`. The compiler tracks the declared length on array symbols, preserves it through emitted `System.Runtime.CompilerServices.FixedLengthArrayAttribute` metadata, allows implicit conversion from `T[N]` to open `T[]`, and uses the fixed length during sequence-pattern/deconstruction analysis.
- Plain local collection literals now infer fixed-length arrays when the total length is statically known. That includes fixed-length array spreads, so expressions like `[...a, 3]` infer a fixed-length result when `a` is `T[N]`, while spreads from open arrays and comprehensions still infer open arrays.
- Fixed-length-array assignment/conversion failures now report size-aware diagnostics for open-array-to-fixed-array and mismatched fixed-length assignments instead of falling back to generic conversion errors.
- Sequence patterns now accept bare `...` as a non-capturing rest segment, so forms like `[first, ...]` and `[first, ..., last]` ignore the unmatched slice without introducing a binding. Captured rest segments like `...rest` may likewise appear in the middle or at the end of the pattern.
- Sequence-pattern captures over fixed-length arrays now preserve inferred segment sizes when the width is statically known. For example, deconstructing `int[4]` with `[a, b, ...rest]` binds `rest` as `int[2]`, and `[..2 head, tail]` over `int[3]` binds `head` as `int[2]`.

Impact:
- Raven now preserves obvious fixed array lengths without forcing annotations in local collection-expression code, while still keeping inference conservative in cases such as comprehensions and open-array spreads where the compiler does not yet model a statically known length.
- Raven now supports postfix nullable suppression via `expr!` as a narrow interop-oriented escape hatch. The parser models it as `SuppressNullableWarningExpression`, nullable references narrow to their underlying non-nullable type without changing runtime codegen, and nullable value types reuse the existing unwrap path. Using `!` now reports warning `RAV0403`, and this also fixes false `RAV0162` unreachable-code warnings on forms like `return value!`.
- Added statement-form conditional pattern binding via `if val pattern = expr { ... }` / `if var pattern = expr { ... }`. The compiler lowers this through the existing pattern-matching machinery, and the dedicated syntax node for the form is now `IfPatternStatement`.
- Statement-form conditional pattern binding now supports typed implicit captures under the outer binding keyword, so forms like `if val x: int = input { ... }` narrow nullable values and bind `x` without requiring an inner `val x: int`.
- Nominal `Type(...)` patterns now work for deconstructable primary-constructor classes and structs in addition to records. Public promoted `val` / `var` parameters synthesize a `Deconstruct` method in declaration order, so class patterns like `if val Person(1, name, _) = person { ... }` bind and type-check the same way as record patterns.
- `for` loop headers now accept an optional outer binding keyword before the iteration target. Forms like `for val item in items { ... }` and `for val Person(1, name, _) in persons { ... }` are supported, and for pattern targets the outer binding keyword supplies the binding mode for otherwise bare captures using the same shorthand rule as deconstruction assignment.
- `match` arms now accept an optional outer binding keyword before the arm pattern. Forms like `val [first, second, ...rest] => ...` and `val Some((x, y)) => ...` are supported, and the outer keyword supplies the binding mode for otherwise bare captures in the arm pattern.
- Structural patterns now support trailing whole-pattern designations consistently across `if val pattern = expr`, `for val pattern in values`, and match arms. Forms like `if val (2, > 0.5) point = input`, `for val Person(1, name, _) person in persons`, and `val Some((x, y)) pair => ...` bind the full matched value when the pattern succeeds.
- Explicit pattern comparisons now use a single comparison-pattern family across `==`, `!=`, `<`, `<=`, `>`, and `>=`. The parser no longer produces a separate explicit-value-pattern syntax node for `== expr`; compiler APIs now expose `ComparisonPatternSyntax` / `BoundComparisonPattern` / `IComparisonPatternOperation` consistently for all operator-led pattern comparisons.
- Comparison and range patterns now require the operand/bound type to match the scrutinee type after plain-type unwrapping. Raven no longer applies ordinary implicit numeric widening inside patterns, so forms like matching an `int` against `> 0.5` now report `RAV1606` instead of silently converting the operand.
- Record-pattern diagnostics now describe the real requirement: the nominal type must support deconstruction, not merely carry the `record` modifier.
- `RAV2704` now suggests the concrete `Task<...>` wrapper Raven expects when an `async` method, property getter, or function expression is annotated with a non-task return type, and async lambdas with that error now suppress the confusing follow-on body conversion diagnostic that previously obscured the root cause.

Impact:
- Swift-style conditional binding can now be written directly in statement form without introducing a separate `is` condition by hand, while still reusing Raven’s existing pattern scoping, shadowing, and flow analysis rules.
- Primary-constructor nominal types participate more naturally in positional matching and deconstruction-based APIs because the compiler now supplies a consistent `Deconstruct` surface for their promoted public state.

## 2026-03-15

### Changed
- `for` loop headers now accept pattern targets in addition to simple identifiers, so forms like `for (val x, 0) in points { ... }` and `for [val head, ..val tail] in values { ... }` lower to per-element pattern guards instead of requiring a manual `if value is ...` inside the loop body.
- Removed the legacy `for each` / `await for each` syntax. Raven now uses `for` and `await for` exclusively, with `_` or an omitted target for element-discarding loops.
- Macro plugins can now report macro-specific validation diagnostics with custom messages and optional argument locations through `MacroExpansionDiagnostic` plus helper methods on macro contexts, without having to manufacture raw compiler `DiagnosticDescriptor` instances.
- The existing `RAV9012` nullable-type guidance now offers a scoped `"Rewrite nullable flow to Option pattern matching"` code fix for simple local flows, rewriting a nullable local plus its immediately following `if x != null` / `if x is not null` branch into an `Option<T>` local and `Some(...)` pattern check when all uses stay inside that guarded flow.
- Style-only source-shape rewrites now use the new context-driven refactoring pipeline instead of built-in analyzer diagnostics. Target-typed union-case rewrites, expression-body/block-body conversions, redundant accessor removal, and string-concatenation rewrites now surface as on-demand editor suggestions without occupying the diagnostics list.
- Added a separate `"Convert if/else to match"` refactoring for pattern-based `if` statements, so control-flow shape changes are independent from the nullable-to-`Option` migration.
- `"Convert if/else to match"` now preserves common complementary union cases when rewriting pattern checks, so `Some(...)` rewrites pair with `None` and `Ok(...)` rewrites pair with `Error` instead of falling back to `_`.
- Raven code actions now expose preview entries that open a before/after diff for both diagnostic-backed fixes and context-driven refactorings, using the same general preview model instead of feature-specific expansion viewers.
- Signature help now behaves more like C#: partial invocations no longer crash extension-method pre-inference, and the language server gathers overloads from the underlying method group so `Foo(` can continue showing the full overload list instead of collapsing to only the currently selected candidate.

Impact:
- Collection iteration can now express filtering and deconstruction directly in the loop header, and the published grammar/editor tooling no longer advertises the retired `each` keyword.
- Macro authors can surface input-validation errors at the macro or argument site using a stable compiler-owned diagnostic path (`RAVM021`) while still keeping existing raw diagnostic emission available for advanced cases.
- Nullable-to-option guidance can now upgrade straightforward user-authored null-guarded locals into idiomatic `Option<T>` flow without crossing broader API boundaries or forcing a separate control-flow shape rewrite.
- Built-in diagnostics are now more focused on policy and correctness guidance, while purely optional shape rewrites come from refactoring providers and no longer require suggestion-mode analyzers.
- Users can inspect the effect of a Raven fix/refactoring before applying it, which makes the new suggestion-only actions usable without having to trust the edit blindly.
- Overload help is now more stable while typing incomplete calls and more useful for overloaded APIs, because the editor keeps showing the full callable surface even after one overload becomes the current best match.

## 2026-03-13

### Changed
- Inline and freestanding positional/list/record/member patterns now require an explicit binding keyword (`val`, `var`, or `let`) to capture variables; bare identifiers in those pattern positions are interpreted as existing-value matches instead. Assignment/declaration deconstruction shorthand such as `(a, b) = expr`, `val (a, b) = expr`, `[a, b] = expr`, and `val [a, b] = expr` is unchanged, and inline collection rest captures now use forms like `..val rest`.
- Collection patterns and collection deconstruction now support fixed-size sequence segments with operator-first syntax such as `[..2 val start, val end]`, alongside `..val rest` / `...val rest`. Strings participate in the same model: single-element captures bind `char`, while fixed/rest segment captures bind `string`.

- Added Roslyn-style syntax formatting hooks: `Formatter.Annotation`,
  `SyntaxAnnotation.ElasticAnnotation`, and elastic trivia helpers on
  `SyntaxFactory`, with `SyntaxNormalizer` updated to honor formatter
  annotations and elastic whitespace.
- Clarified the syntax API docs to state that `SyntaxFactory` creates raw
  structured nodes that callers must format or attach trivia to explicitly.

### Added
- Added initial macro-system scaffolding: `#[MacroName]` syntax is now recognized as a distinct macro-style annotation surface, and public .NET plugin contracts were introduced under `Raven.CodeAnalysis.Macros`.
- Added targeted parser/semantic tests for macro-style attributes and plugin reference discovery.
- Added a sample project layout under `samples/projects` showing the intended `AddEquatable` Raven source and companion .NET macro plugin shape.
- Added project-system/compiler support for `RavenMacro` assembly references plus initial macro diagnostics for unknown/duplicate/invalid attached macros and plugin load failures.
- Added generic attached-macro expansion invocation and caching on `SemanticModel`, including plugin diagnostics and expansion-failure diagnostics, so tooling can inspect expansion results without compiler-side macro synthesis.
- Added optional replacement-declaration support to `MacroExpansionResult` so attached macros can move beyond additive member generation toward property/declaration rewriting scenarios.

### Changed
- Fixed generated TargetFramework handling so SDK-style projects with an explicit top-level `func Main() -> unit` no longer synthesize a competing entry point from the generated framework-attribute document.
- Fixed value-type indexer call emission so Raven-authored macro plugins can safely access struct-backed syntax collections without generating invalid IL.
- `use` declarations in async contexts now prefer `IAsyncDisposable.DisposeAsync()` when available and fall back to `IDisposable.Dispose()` otherwise, while keeping sync contexts on ordinary `Dispose()`.
- Attached macro replacement/introduction now participates in semantic declaration binding for type members, so replacement properties and generated members show up through declared-symbol lookup instead of remaining expansion-only metadata.
- Attached macro-generated syntax now participates in emit as well as semantic binding, so introduced methods and replacement properties change the generated IL instead of remaining tooling-only expansions.
- MSBuild `RavenMacro` items can now point at Raven macro projects directly, and the project system will build/load the current plugin assembly instead of silently using a stale checked binary.
- Added an initial macro-expansion editor experience: hovering a macro shows an expansion preview, and VS Code now offers a `Show macro expansion` code action that opens the rendered expansion in a preview editor.
- Fixed the Raven-authored `#[Observable]` sample macro to use the property type itself instead of the full type-annotation clause, so the sample now produces a real replacement setter and raises `PropertyChanged` as intended.
- Macro attributes now use `#[...]` instead of escaped attribute identifiers, `#` only tokenizes that way when immediately followed by `[`, and the VS Code grammar now highlights macro attributes separately from ordinary attributes.
- Macro project loading is now deterministic across target frameworks and dependencies: Raven-authored macro projects emit under framework-specific output folders, rebuild inputs include referenced project outputs, and macro load contexts no longer reuse arbitrary same-name process assemblies.
- Metadata methods with unreadable signatures no longer collapse to arity-zero methods during symbol loading; the compiler now preserves them as invalid signatures instead of silently rebinding them as parameterless APIs.
- Attached macro plugins now receive both the raw parsed argument list through `AttachedMacroContext.ArgumentList` and a convenience parsed view through `AttachedMacroContext.Arguments`, where each `MacroArgument` exposes both a richer constant representation and a direct CLR `Value`.
- Added `IMacroDefinition<TParameters>` as the public marker for the typed macro-parameter-object direction, so attached macros can move toward attribute-like argument binding and editor experience without changing invocation syntax again.
- Added `IAttachedDeclarationMacro<TParameters>` and the first compiler-bound typed-parameter path for attached macros: positional arguments bind through a single public constructor, named arguments bind through writable properties, and invalid names/conversions now report dedicated macro diagnostics before expansion.
- Added invocable macros with `name!(...)` syntax, typed parameter binding, semantic-model expansion lookup, and initial language-server preview/definition support.
- Macro argument constant values are now evaluated without re-entering semantic diagnostics during expansion, so macros can read literal argument values without recursively re-triggering their own expansion and blowing the stack.
- Accessor parsing and formatting now preserve explicit same-line `;` separators, and `SyntaxNormalizer` inserts line breaks between adjacent accessors and block statements when raw generated syntax omits trivia, so macro expansion previews stay readable without requiring macros to hand-format every token.
- `SyntaxFactory.ArrowExpressionClause(...)` now defaults to the fat arrow token `=>` at the syntax-model level, so generated accessor and member expression bodies no longer drift back to pointer-style `->` after regeneration.
- `SyntaxFactory` token convenience members now return fresh token instances instead of reusing shared singleton tokens, so Raven-authored macros can safely use helpers like `CommaToken` and `SetKeyword` multiple times while building detached syntax trees.
- Statement factory convenience overloads now default `TerminatorToken` to `SyntaxKind.None`, matching the parser’s newline-as-trivia model so raw `SyntaxFactory` statements no longer synthesize newline terminator tokens.
- `SyntaxFactory` convenience overloads can now be defined explicitly in `Syntax/Factories.xml`, and the node generator validates those overload definitions against the syntax model so invalid slot mappings and hazardous combinations like non-null `Body` plus `ExpressionBody` are rejected during generation.
- Nodes with explicit `Syntax/Factories.xml` definitions now expose only those validated red `SyntaxFactory` overloads, instead of also publishing a raw full-slot overload that could bypass invariants such as `AccessorList` plus `ExpressionBody` on the same declaration.
- Explicit syntax-factory overloads can now declare carefully-chosen aliases such as `StoredPropertyDeclaration`, with generated XML docs that make clear the alias is only a descriptive wrapper over the canonical factory shape.
- `Raven.CodeAnalysis` now emits XML documentation files, and PE symbol documentation lookup correctly resolves sidecar XML member IDs for generic parameter types, so Raven code can consume generated `SyntaxFactory` documentation from metadata references.
- Metadata documentation lookup now supports assembly-adjacent Markdown sidecars (`<AssemblyName>.docs/manifest.json` + symbol files), prefers Markdown over XML when both exist, and uses hashed XML-doc-ID filenames to keep metadata doc paths stable and filesystem-safe.
- Hover and signature help now render XML documentation comments into readable Markdown sections instead of showing raw XML fragments, so metadata docs from XML sidecars display cleanly in the editor.
- Markdown documentation comments now support structured `.NET`-style block tags such as `@param`, `@typeparam`, `@returns`, and `@remarks`, and the shared documentation formatter renders those tags into clean hover/signature-help sections instead of showing the raw tag lines.
- Added a sibling-project `markdown-docs` sample that exercises Markdown documentation, structured tags, `xref:` links, and XML/Markdown sidecar emission across a library and consumer project.
- Hover and signature help now rewrite documentation `xref:` links into actionable editor commands that open Raven symbol documentation pages, instead of degrading those references to plain display text.
- Markdown sidecar files may now carry optional top-of-file front matter such as `xref: ...`; that metadata is stripped before rendering and used only to bind/validate the document against a specific symbol.
- Markdown documentation structure extraction is now exposed through a shared API, and XML emission reuses that extracted summary/parameter/returns/remarks shape instead of flattening Markdown comments into a single raw `<summary>` blob.
- Documentation extraction is now centered on a format-neutral Raven documentation structure, so both Markdown and XML comments project into the same intermediate model before being rendered or emitted.
- Project builds now require an explicit `GenerateXmlDocumentationFromMarkdownComments` opt-in before Markdown-authored comments are projected into emitted XML documentation; XML-authored comments continue to emit normally without that flag.
- Recognized Markdown documentation headings such as `### Remarks` now flow through the shared documentation structure instead of being rendered once as raw body text and again as a structured section, so hover/signature-help output no longer duplicates those sections.
- Delegate parameter inference is now covered for both direct metadata-delegate assignment and `PropertyChanged += (sender, args) => ...` event subscriptions, including the observable sample shape.
- The `macro-observable` sample now uses inferred lambda parameter types for its `PropertyChanged` handler, matching ordinary delegate assignment behavior.
- Lambda parameter declarations in target-typed function expressions now resolve through the same contextual semantic binding as identifiers inside the body, and compound assignment statements now surface stable assignment operations instead of crashing operation traversal.
- The language server now keeps project-backed documents stable across multi-project workspaces: sibling-project files can be resolved by URI on demand, and closing an open project document no longer removes it from the underlying workspace project graph.
- Language-server diagnostics now match source-backed compiler diagnostics by file path instead of requiring the exact same syntax-tree instance, so compiler `Info`/hint diagnostics keep showing up for open documents instead of only analyzer suggestions surviving the filter.
- Semantic diagnostics no longer crash on malformed invocations inside match arms; argument binding now tolerates missing argument nodes and continues reporting parser/binder diagnostics.
- Top-level and namespace parsing now correctly distinguishes sequence-pattern assignment statements from attribute/declaration preludes, so `[val first, val second] = values` no longer gets misparsed as a broken attribute list.
- Hover resolution inside lambda bodies is now more robust: member-name tokens are resolved before enclosing-block locals can hijack them, and lambda pattern locals no longer get misidentified as plain parameters.
- Attached macros can now return syntax built directly with `SyntaxFactory` without needing synthetic source rooting first; replacement members are contextualized against the real containing declaration before binding/emit, and detached generated syntax no longer crashes source symbol or method-body emission paths.
- Project-reference compilations now force source declaration symbols for referenced Raven projects before they are exposed as `CompilationReference`s, so sibling-project source types participate in name binding and editor navigation instead of degrading to `Error` across workspace boundaries.
- `Go to definition` now resolves `#[MacroName]` sites back to the macro declaration project when the macro project is open in the workspace, using the macro reference’s source project path to map the loaded macro type back to source.
- `Go to definition` and expansion preview now also work for invocable macro invocations such as `answer!()`.
- Fixed `SeekableTextSource.PeekChar(offset, ...)` so offset-aware peeks actually honor the requested offset; this was required to keep `#pragma` on the directive path while adding invocable `name!(...)` parsing.

Impact:
- Raven now has a stable syntax and host API foundation for attached macros without routing them through the normal CLR attribute pipeline.
- Plugin authors have a concrete contract to target, Raven projects can point at macro plugin assemblies, and the compiler can now execute attached macros generically while keeping generated-member semantics out of the compiler for now.
- Raven-authored macro plugins now load cleanly even when they index into value-type syntax collections, and SDK-style executable projects no longer hit spurious entry-point ambiguity from generated framework metadata.
- Macro-driven member replacement is now visible to semantic tooling, and the editor can surface the generated expansion without requiring a debugger or ad hoc compiler logging.
- The Raven-authored observable sample now exercises a real end-to-end replacement macro path instead of silently falling back to the source auto-property.
- Multi-target workspaces can now reference the same Raven-authored macro project without reusing the wrong plugin binary, and metadata probing no longer risks rebinding unreadable APIs as parameterless methods.
- Attached macros can now safely inspect literal argument constants during expansion, and the observable sample no longer appears to hang when the plugin reads `context.Arguments[0].Constant`.
- The macro contract now has an explicit typed-parameter direction, aligning future completion/signature help and argument diagnostics with the way normal attributes are presented in the IDE.
- Raw `SyntaxFactory`-built macro expansions now display with sensible accessor and statement layout in the editor even when the macro only supplies structural terminators instead of fully formatted trivia.
- Macro expansion hover/code-action previews are stable again after syntax regeneration, because detached `SyntaxFactory` expression bodies now render with `=>` consistently.
- Macro expansion hover/code-action previews no longer disappear when a macro builds syntax from repeated `SyntaxFactory` token helpers, because formatter rewrites now see distinct token identities instead of duplicate singleton token objects.
- `SyntaxFactory` statement builders now produce structurally terminated statements by default, keeping the API focused on syntax structure while leaving indentation and spacing to normal formatting.
- Public syntax-factory API shape is no longer forced to follow slot heuristics alone; explicit factory definitions now let Raven control convenience overloads separately from raw tree structure while keeping the generated API validated against the underlying slots.
- Red `SyntaxFactory` now trends toward valid-by-construction APIs for nodes with explicit factory definitions, while low-level tests can still use node constructors when they intentionally need malformed or manually-tokenized syntax.
- Raven-authored tools and macro projects can now surface XML documentation from referenced `Raven.CodeAnalysis` APIs such as `SyntaxFactory` aliases instead of seeing empty metadata docs.
- Raven-authored tools and future RavenDoc output can target one shared metadata documentation convention, with Markdown sidecars taking precedence while preserving XML fallback for ordinary .NET libraries.
- Cross-project workspace navigation is now reliable for both normal Raven project references and open Raven macro projects, so definition requests no longer fall back to same-file error locals or stay stuck on the `#[]` use site.
- Delegate inference behavior around event subscriptions is now locked by focused tests, and the observable sample demonstrates the inferred-parameter form directly.
- Hover/symbol lookup for inferred lambda parameters is now consistent with the compiler’s actual binding, and operation-based tooling no longer trips over `+=` statements while walking child operations.
- Hover/code-action requests for files in referenced sibling projects no longer lose their semantic model because the LSP workspace was deleting real project documents on close or relying solely on transient open-document ownership.
- Open-document diagnostics in the editor are now resilient to equivalent syntax-tree instances, which fixes missing compiler hints/information diagnostics in the normal LSP publish path.
- Broken source inside a match arm now degrades to diagnostics instead of throwing a null-reference exception during semantic-model construction.
- Sequence-pattern assignment now binds from the correct syntax shape at top level and inside namespaces, which restores parser/semantic coverage for destructuring assignment scenarios.
- Hover over member-access names and lambda pattern locals is now less sensitive to stale or over-broad fallback resolution, reducing false symbol results in the language server.
- Raven-authored macros can now construct generated declarations structurally and preserve reused source syntax such as property initializers, instead of having to round-trip through parsed helper strings or synthetic wrapper trees.

## 2026-03-12

### Added
- Expanded Operations API coverage for newer language constructs and bound nodes.
- Added targeted sample coverage around generic parsing with static interface constraints.
- Added style analyzer + code fix to convert expression-bodied members to block-bodied form.
- Added an MSBuild-backed Raven project-system service so workspaces can open SDK-style project files with `RavenCompile` items and traverse `ProjectReference` through the project-system abstraction.

Impact:
- Compiler API consumers can inspect more semantics directly.
- Regressions in generic-constraint scenarios are easier to catch with samples.
- Raven workspace consumers are no longer limited to the custom `.ravenproj` file format.

### Changed
- Null-assignment diagnostics were tightened and message quality improved (clearer assignment errors and hint formatting).
- Static interface member resolution and generic constraint checks were corrected for `IParsable<T>`-style flows.
- Cascade behavior after failed generic binding was reduced to avoid misleading downstream errors.
- Generic method calls with explicit type arguments now follow C# more closely by skipping extra method-type inference passes for later lambda arguments, and overload reporting suppresses more downstream cascades when an argument already carries an error type.
- Several binder/codegen regression fixes landed (including interpolation/object-dumper/runtime sample paths).
- Hover/signature display for promoted primary-constructor parameters now preserves binding keyword semantics (`val`/`var`) when the parameter maps to a property.
- Compiler projects were retargeted from `net10.0` to `net10.0` (including build scripts/default framework switches).
- The primary Raven CLI command name is now `rvn`, and project scaffolding/help now advertise SDK-style `.rvnproj` files.

Impact:
- Fewer false diagnostics and better first-error quality.
- Fewer compile-success/runtime-fail scenarios in generic and interpolation-heavy code.

### Removed
- Removed stale/incorrect operation naming in favor of updated terminology alignment (for example, moving from switch-centric naming toward match-centric naming where applicable).

Impact:
- Operations API is more consistent with current language semantics.

---

## 2026-03 (early to mid)

### Added
- Added destructuring and pattern expressiveness upgrades: nested patterns, explicit value patterns, sequence deconstruction support across more shapes.
- Added collection builder support and spread/target-type inference improvements.
- Added analyzers/code fixes for expression-body preferences and diagnostic suppression directives.

Impact:
- Pattern-based code became more expressive and concise.
- Collection inference became more predictable in real-world generic code.

### Changed
- Function syntax direction shifted toward first-class function expressions and updated signature/hint presentation.
- Parameter deconstruction support expanded (including lambda parameter deconstruction).
- Parser hardening for argument lists and continuation/newline-sensitive forms.

Impact:
- Improved ergonomics for functional style and lambda-heavy APIs.
- Reduced parser drift on edge-case call syntaxes.

### Removed
- Removed residual syntax/display traces that no longer match current function and parameter terminology.

Impact:
- Tooling output better matches current language surface.

---

## 2026-02

### Added
- Added/expanded language server capabilities: hover docs, completions, signature help, code actions, symbol outline, logging hooks.
- Added project-system and runtime integration work: framework references, NuGet support, output layout improvements, .editorconfig participation.
- Added async runtime support/stabilization work (including runtime async and ValueTask-oriented paths).
- Added richer pattern and control-flow support: range patterns, guarded matching improvements, return-expression and throw-expression support.
- Added OOP surface enhancements: abstract classes, interface support maturation, property/accessor and constructor-related semantics.

Impact:
- Authoring/debugging experience improved materially in editor workflows.
- More practical .NET integration for non-trivial Raven projects.
- Broader set of control-flow/pattern constructs compile and run reliably.

### Changed
- Match semantics and exhaustiveness checks were repeatedly hardened (including diagnostics and generic display improvements).
- Async lowering behavior was stabilized across edge cases (implicit return interactions, try/catch flows, lambda paths).
- Accessibility/default-member behavior and declaration rules evolved, with related diagnostic updates.

Impact:
- Fewer runtime surprises in async/match heavy code.
- Stricter, clearer declaration behavior for class members and access control.

### Removed
- Removed type unions and type literals from active language surface (and associated normalization/parsing paths).
- Removed named constructors feature.
- Removed legacy `Try*` LINQ extension route.

Impact:
- Breaking change for code depending on union/literal type syntax.
- Language surface became narrower and easier to stabilize.

---

## 2025-09 (from 2025-09-12 onward)

### Added
- Added generics foundation and constraints across types/methods.
- Added interface declarations and base-list support for classes/interfaces.
- Added extension-method consumption and lowering support (including staged parity improvements).
- Added Operations API initial infrastructure.
- Added attribute support across assembly/type/member/parameter/return contexts.
- Added control-flow/codegen support for break/continue, goto/labels, and more lowering targets.
- Added CLI and diagnostics tooling improvements (`-bt`, diagnostics-only highlighting, source-symbol/bound dumps).

Impact:
- Major expansion in language expressiveness and tooling introspection.
- Better parity with .NET expectations for attributes, interfaces, and generic constraints.

### Changed
- Overload resolution and conversion logic was hardened (nullable/lambda/extension interactions, byref matching, generic substitution paths).
- Match lowering and diagnostics were corrected for null/literal/value-type cases and exhaustiveness flows.
- Parser robustness improved for rewinds, continuations, skipped tokens, and missing-terminator recovery.

Impact:
- More deterministic binding decisions.
- Better diagnostic precision and fewer parser-induced semantic cascades.

### Removed
- Removed or phased out unstable/unsupported intermediate behavior around extension and union-related paths as the model converged.

Impact:
- Some experimental edge behavior no longer compiles; diagnostics are now more explicit.

---

## Migration Notes

- If old code assigns `null` to non-nullable types, migrate to nullable/optional forms.
- If old code uses union/type-literal syntax, migrate to current Raven constructs.
- Re-check overload-heavy calls (especially lambdas/extensions/generics) because binder behavior is now stricter and more correct.
- For compiler API integrations, prefer current Operations API names/shapes aligned to match-oriented semantics.
- Changed: invocation arguments for `ref`, `out`, and `in` parameters now use explicit call-site keywords instead of `&` at ordinary call sites. Raven now supports `Set(ref value)`, `TryParse(text, out result)`, and declaration forms like `TryParse(text, out var result)` and `TryParse(text, out val result)`.
- Added a sibling-project `samples/projects/macro-invocable` sample showing a Raven-authored invocable macro plugin and executable app project using `add!(...)`.
- Added a sibling-project `samples/projects/macro-reactive` sample showing an attached property macro and an invocable subscription macro working together in Raven-authored projects.
- Changed the VS Code extension defaults to disable color decorators in Raven files so invocable macros like `add!(...)` do not trigger hex-color pickers.
- Changed macro contracts so `MacroKind` is inferred from `IAttachedDeclarationMacro` and `IInvocableMacro`, removing redundant boilerplate from implementations.
- Changed `macro-reactive` to use `System.Reactive` and `IObservable<T>`/`Subject<T>` in the sample runtime shape instead of a custom in-sample observable type.
- Fixed sequence-point emission for macro-generated zero-width spans so generic introduced-member initializers no longer crash emit.
- Changed: compiler-emitted documentation now writes symbol-addressable outputs.
  Markdown uses assembly-adjacent `.docs/` sidecars with an `invariant/`
  locale root, and XML uses standard `<doc><members>` symbol IDs instead of the
  old file/line dump format. This aligns emitted docs with metadata lookup in
  the IDE/compiler and leaves room for RavenDoc/localization integration later.
- Changed: Raven's workspace/MSBuild project model now preserves
  `GenerateDocumentationFile`, `GenerateMarkdownDocumentationFile`,
  `DocumentationFile`, and `MarkdownDocumentationOutputPath` on open/save so
  documentation emission settings round-trip cleanly through project editing.
## Unreleased

- **2026-10-07:** Add search controls only to the site header, preserving API hero
  headers without duplicate IDs. Derive untitled article/browser/search labels from
  their first heading rather than the Markdown filename.

- **2026-10-07:** Add library namespace overviews and point website links to
  unpublished compiler design records at their repository sources. Preserve
  System namespace comments when the compiler creates its unit-type namespace.

- **2026-10-07:** Preserve namespace documentation on canonical source and merged
  namespace symbols, export/import `N:` comments through Markdown/XML sidecars,
  and render authored namespace additions in RavenDoc. No target contract or IL change.

- **2026-10-07:** List public nested types and their members when RavenDoc selects
  an outer type, under an explicit Nested types heading. Keep union cases separate.

- **2026-10-07:** Add optional RavenDoc code-copy buttons, preserving sample
  whitespace and reporting clipboard success/failure accessibly.

- **2026-10-07:** Add configurable RavenDoc site-wide search for authored pages
  and API references, with a navbar icon, retained queries, local ranked results
  and combined-site indexing.

- **2026-10-07:** Publish the entire Raven website with RavenDoc, preserving article
  and library API URLs, landing-page design, section navigation and playground
  examples. Remove the DocFX tool and configuration; expose API references in the header.

### Added
- Added a separate context-driven code refactoring provider pipeline so editor suggestions can appear without requiring a backing diagnostic. The workspace and language server now surface diagnostic-backed quick fixes and diagnostic-free refactorings as distinct code action sources.
- RavenDoc now publishes Raven API-reference sites from `.rvnproj` projects,
  individual source files, source directories, or compiled libraries with
  adjacent Markdown `.docs` sidecars. Its built-in responsive presentation now
  uses Raven-specific navigation, branding, light/dark styling, and offline
  syntax highlighting for fenced Raven code.
- RavenDoc and the browser Playground now share a consolidated Raven visual
  foundation across light and dark modes, including brand, color, typography,
  surface, and code-presentation tokens. The Playground's Monaco editor follows
  the active system color scheme with matching Raven syntax themes, and its
  persisted theme selector can explicitly choose System, Light, or Dark.

### Changed
- Removed the legacy `new Foo(...)` object-creation syntax. Raven object construction now uses direct type invocation (`Foo(...)`) consistently across parsing, samples, and tests.
- Top-level type declarations are now hoisted for binding, so console-app file-scope code can be interleaved with `class`, `struct`, `record`, `enum`, `union`, `interface`, and `delegate` declarations without triggering ordering diagnostics.
- Parenthesized unions now support nominal deconstruction patterns over their declared member types, so matches like `Cash(val amount)` and `Card(val reference)` lower through the same `TryGetValue` carrier extraction path as `Cash cash` and `Card card`.
- Function expressions can now be iterator generators both with declared iterator return types and with inferred iterator return types. Raven now lowers `yield` inside lambda/function-expression bodies to the same synthesized iterator state machines used for ordinary functions, including `IEnumerable<T>` and `IAsyncEnumerable<T>` shapes.

Impact:
- Higher-order Raven APIs can now keep generator logic inline in function expressions instead of forcing local helper functions just to use `yield`.
