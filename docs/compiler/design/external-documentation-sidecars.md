# External Documentation Sidecars

Raven supports loading external documentation for metadata symbols from files
stored next to a referenced assembly. The convention is designed to work both
for normal build output folders and for NuGet package layouts.

## Goals

- Support richer Markdown documentation for metadata symbols.
- Preserve ordinary `.xml` documentation compatibility for .NET libraries.
- Prefer Markdown when both formats are available.
- Use a stable symbol identity that matches the existing .NET documentation
  ecosystem.
- Leave room for RavenDoc to become a producer of Markdown sidecars later,
  without making RavenDoc a required runtime dependency for lookup.

## Emitting from a compilation

The compiler completes source declarations before caching documentation
entries. Callers can request XML or Markdown without running diagnostics
first. XML output with Markdown excluded uses a separate set of entries,
so the order of requests does not change the result. Synthesized default
and static constructors do not repeat the type's comment.

Use `symbol.TryGetDocumentationId(out var id)` to obtain the same ID as
the emitter, including parameter types for overloads. For a symbol without
a documentation ID, such as a local, the method returns false and sets
`id` to an empty string.

## Assembly-adjacent layout

Given an assembly:

```text
MyLib.dll
MyLib.xml
MyLib.docs/
  manifest.json
  invariant/
    symbols/
      T/
      M/
      P/
      E/
      F/
```

The `.docs` directory is adjacent to the assembly and uses the same base name.

Example:

```text
lib/net10.0/MyLib.dll
lib/net10.0/MyLib.xml
lib/net10.0/MyLib.docs/
```

This same layout is valid for local build output and for NuGet packages under
`lib/<tfm>/`.

## Declaration lines for native assemblies

When a neoCLR project emits Markdown documentation, the compiler also writes
`declarations.json` in the assembly's `.docs` directory. Each documentation ID
identifies a declaration, including the generic arity and parameter types of a method.
The map records the one-based identifier line, source filename and SHA-256 of
the source text encoded as UTF-8. It also records the SHA-256 of the assembly image.

RavenDoc uses the map beside a referenced assembly when that image matches. It
resolves each recorded filename and source hash against the configured repository
paths. Each overload gets its own link. A stale map, modified source file or
ambiguous source path leaves the existing file-level lookup available.
Source-based documentation uses syntax-tree locations directly. This map can cover
declarations such as interfaces and abstract methods that have no executable body.

The compiler records namespace or module functions and excludes nested
functions and file-local functions in executable code. A local declaration
can have the same name and signature as a module member and must not supply
its source link.

`DocumentationDeclarationMap.Read` returns null for a missing map, invalid
JSON, unsupported version, mismatched image or I/O failure. It also rejects
null location lists and entries, missing filenames or hashes and nonpositive
line numbers. Consumers can continue with file-level lookup. The JSON file
is optional and has no effect on assembly metadata.

## Declaration lines for .NET assemblies

RavenDoc can link a C# declaration in a compiled assembly to GitHub when the
assembly has a matching portable PDB and GitHub Source Link mappings. The PDB
can be embedded in the DLL or placed beside it. RavenDoc checks the document
checksum and matches the C# declaration to the imported symbol by XML
documentation ID. Two overloads link to their respective identifiers. An
interface method can link to its declaration even if its file contains no
executable code.

Embedded C# source works without a checkout. For a local checkout, include the
source directory in `sourceRepository.paths`. To allow fetching missing
documents, set `sourceRepository.downloadSourceLinkDocuments` to `true`.
Downloads are opt-in and limited to commit-pinned raw GitHub URLs for the
configured repository. RavenDoc checks the PDB checksum before using downloaded
text. Missing or mismatched symbols and unverified documents leave existing
file-level links available. Other source languages and Source Link hosts
currently use the existing source-link behavior.

## Lookup precedence

When Raven resolves documentation for a metadata symbol from a referenced
assembly:

1. Probe `<AssemblyName>.docs/manifest.json`
2. If a Markdown symbol file exists for the requested symbol, use it
3. Otherwise probe `<AssemblyName>.xml`
4. If neither source contains the symbol, return no external documentation

Source symbols still use attached source documentation comments directly.

## Documentation model

Raven normalizes authored documentation into a Raven-native semantic model and
then emits or renders projections from that model:

- Markdown is the default authored content and preferred Raven projection.
- XML is an explicit input and a compatibility projection.
- RavenDoc is the HTML/documentation-site layer, not the storage format for
  either one.

This means:

- Markdown sidecars store raw Markdown exactly as authored.
- Adjacent XML sidecars remain XML and are not treated as Markdown artifacts.
- Consumers can use the structured model while renderers retain access to the
  source representation.
- Raven documentation roles and aliases project to the established .NET XML
  element names; Raven source does not have to imitate XML syntax exactly.

See [Raven Documentation Model](./raven-documentation-model.md) for the
authoring, projection, and editor principles.

## Manifest

`manifest.json` describes the sidecar structure. Version 1 uses a minimal
schema:

```json
{
  "formatVersion": 1,
  "assemblyName": "MyLib",
  "documentationFormat": "markdown",
  "idFormat": "doc-comment-id",
  "defaultLocale": "invariant",
  "locales": ["invariant"],
  "symbolsPath": "symbols"
}
```

Notes:

- `formatVersion` is required and must currently be `1`.
- `symbolsPath` is optional and defaults to `symbols`.
- `assemblyName`, `documentationFormat`, and `idFormat` are descriptive in v1
  and may be validated more strictly later.
- `defaultLocale` and `locales` reserve the localization shape. The compiler
  currently emits an invariant locale root only.

## Symbol identity

Symbol files are keyed by XML documentation comment IDs.

Examples:

- `T:Raven.CodeAnalysis.Syntax.SyntaxFactory`
- `M:Raven.CodeAnalysis.Syntax.SyntaxFactory.StoredPropertyDeclaration(...)`
- `P:My.Namespace.Widget.Title`

Raven uses these IDs for both XML and Markdown metadata documentation so that:

- the identity format is already well understood,
- metadata lookup stays compatible with the .NET ecosystem,
- Markdown and XML can coexist for the same referenced assembly.

The shared symbol identity does not imply a shared content model. It only gives
both formats the same addressing scheme.

## Markdown symbol file paths

For v1, the symbol file path is:

```text
<docs-root>/<locale>/<symbolsPath>/<kind>/<sha256-hex-of-doc-id-without-prefix>.md
```

This keeps filenames stable and avoids path-length issues for long generic
member signatures.

The first character before the documentation ID colon becomes the kind
directory:

- `T`
- `M`
- `P`
- `E`
- `F`

The remainder of the documentation ID is hashed using SHA-256 and written as a
lowercase hexadecimal filename.

The built-in compiler emitter currently writes all Markdown sidecars under the
`invariant/` locale root.

## Markdown file content

Each symbol file contains Markdown content and may begin with optional
front matter.

Example:

```md
---
xref: M:Raven.CodeAnalysis.Syntax.SyntaxFactory.StoredPropertyDeclaration(...)
---

# StoredPropertyDeclaration

Creates a stored property declaration with an initializer.

## Remarks

Alias for `PropertyDeclaration`. Prefer the canonical factory name unless the
alias is clearer at the call site.
```

Front matter is optional and is treated as metadata, not rendered content.

Current supported field:

- `xref`
  The XML documentation comment ID for the symbol this file documents.

Rules:

- Front matter must appear at the top of the file, delimited by `---` lines.
- An empty front-matter block is valid and is stripped just like a nonempty block;
  body whitespace after the closing delimiter is preserved.
- The loader strips front matter before creating the Markdown
  `DocumentationComment`.
- If `xref` is present and does not match the requested symbol, the Markdown
  sidecar entry is ignored and normal XML fallback still applies.

This keeps Markdown presentation-oriented while still allowing a sidecar file
to carry enough metadata to bind it to a specific symbol.

## Emission and future RavenDoc integration

Raven’s metadata lookup does not require RavenDoc.

However, RavenDoc is the natural future producer for Markdown sidecars because
it already understands Raven-authored Markdown documentation and symbol-aware
links. A later step can add:

- RavenDoc generation that targets the sidecar layout directly
- localized documentation emission beyond the invariant root

The built-in compiler comment emitter already produces the `.docs/` layout for
Markdown output. XML output remains a normal `.xml` sidecar. The loader
intentionally treats RavenDoc as a future producer concern, not a lookup
dependency.

For the editor-facing presentation story built on top of these sidecars, see
[Editor Documentation Experience](./editor-documentation-experience.md).

## Project properties

Library projects emit both sidecars by default. The project-system knobs are:

- `RavenGenerateDocumentation`
  Controls the default documentation bundle. It defaults to `true` for
  libraries. Setting it to `false` disables both outputs unless an individual
  output property is explicitly enabled.

- `GenerateDocumentationFile`
  Emits adjacent XML documentation. Defaults to the bundle setting.
- `GenerateMarkdownDocumentationFile`
  Emits assembly-adjacent Markdown sidecars. Defaults to the bundle setting.
- `GenerateXmlDocumentationFromMarkdownComments`
  Projects Markdown-authored comments into compatible XML documentation.
  Defaults to the bundle setting.
- `DocumentationFile`
  Optional explicit XML output path.
- `MarkdownDocumentationOutputPath`
  Optional explicit Markdown sidecar output path.

These are carried through Raven's MSBuild workspace model so open/save
round-trips preserve the documentation configuration even when the actual build
execution still comes from the compiler/CLI path.

## Current implementation status

Implemented:

- assembly-adjacent Markdown sidecar probing
- manifest-based Markdown lookup
- compiler emission of `.docs/` sidecars from source documentation comments
  under an invariant locale root
- default dual Markdown and XML emission for Raven library projects
- automatic XML and Markdown sidecar inclusion in `dotnet pack` output
- copy-local XML and Markdown sidecar propagation to consumer build output
- Markdown-over-XML precedence for metadata symbols
- XML fallback from adjacent sidecar XML documentation files

Not yet implemented:

- RavenDoc generation into this structure
- multi-language/localized documentation variants beyond the reserved invariant
  locale root
- richer manifest validation
