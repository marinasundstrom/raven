# Documentation comment values

`DocumentationComment` is an immutable reference-type value object. Equality and
hashing include the format, raw text, normalized content, body, multiline flag,
and ordered tag values. Independently parsed comments with the same contents
compare equal through `IEquatable<DocumentationComment>`, `Equals(object)`, `==`
and `!=`. Null is unequal to a comment. Raw-text differences remain significant,
even when normalization produces the same body.

`DocumentationTag` remains a record class: kind, name, optional argument and
content define its value. The comment's tag array is compared by its elements,
not by its backing-array identity. `DocumentationComment` retains explicit value
members and its private constructor so callers cannot bypass parsing invariants;
a default record equality implementation would not provide structural array
comparison. The mutable internal tag builder retains reference identity.

The Raven implementation preserves the C# parsing and normalization behavior:

- `TryParse` accepts documentation-comment trivia and returns false with a null
  output for other trivia kinds.
- Prefix removal and common-indentation normalization preserve partial tab widths.
- Markdown tags retain their source spelling, recognized kind, argument and
  continuation text; XML content is preserved without Markdown tag extraction.
- Internal creation and merge helpers retain their existing ordering and
  single-comment identity behavior.
- Blank-line trimming uses an array range, avoiding repeated front removal from
  a list while preserving interior blank lines.

Shared C# tests cover these contracts against both implementations. Existing
trivia tests also run against the selected syntax implementation. Display-formatting tests now also run against both implementations. Semantic symbol
attachment still uses the C# compiler until its dependent components are ported. This work does not generate RavenDoc output or qualify
native neoCLR execution; the values and parsing rules are target-independent.

## Markdown source classification

DocumentationMarkdownClassifier and its enum/readonly record result now have
parallel C# and Raven implementations. Results use absolute source spans, sorted
without overlap. Fence state suppresses tag/link interpretation inside code.
Inline code that encloses link-like text is classified as code; a link whose label
contains backticks remains a link. Unmatched code delimiters do not hide later
links. These results feed the language server's existing documentation semantic
token kinds; no client protocol or TextMate grammar change is required.

Shared tests exercise LF/CRLF offsets, mismatched fence characters, ordinary trivia,
incomplete constructs, code/link precedence and classification value semantics.
They execute on modern .NET, without RavenDoc generation or native neoCLR hosting.

## Display formatting

DocumentationDisplayFormatter has parallel C# and Raven implementations. Markdown
sections use the shared structure extractor; XML is rendered with its existing
paragraph, inline-reference and named-section rules. Malformed XML or content with
no recognized sections falls back to an XML code fence. Empty input returns null.
The optional link mode preserves labels and independently URI-encodes labels and
reference targets in raven-doc links. Shared tests check these outputs without
running RavenDoc or generating a site.

The language server's DocumentationMarkdownFormatter remains a presentation wrapper
around this API. XML, regex and URI APIs are host dependencies; this port validates
modern .NET and does not establish native neoCLR hosting.

## Format-neutral model values

RavenDocumentationLoader projects XML and Markdown into the same section and
association roles, preserving original format/text and optional inheritance
reference. Lookup returns the first matching section and associations in source
order. Null input produces a model with initialized empty collections.

RavenDocumentation now has explicit value equality in C# and Raven. Equals,
IEquatable, ==/!= and hashing include SourceFormat, SourceText, InheritedFrom and
ordered section/association values. Independent loads of the same content compare
equal; differing source formats or text remain significant even when their role
projections match. This changes the former reference-equality behavior. The class
retains its internal constructor and get-only members; it is not converted to a
record because default immutable-array equality would use storage identity.
DocumentationSection and DocumentationAssociation remain record classes.

The original loader normalization test now belongs to the shared model contract
suite alongside equality, null handling, ordering and lookup cases. Both source
implementations execute these C# tests on modern .NET.
