# Abrupt block result emission

The .NET emitter must not store, reload or discard a result after an expression
that unconditionally transfers control. Reuse shared `BoundNodeFacts` abrupt-flow
classification for final block expressions and wrapped expression statements.
Return/throw emission continues to own resource cleanup. The expression and
statement emitters remain unported C# owners; the shared facts already exist in
both source languages.

This corrects invalid IL exposed by the translated metadata normalizer and decimal
helpers: unreachable result bookkeeping distorted persisted maximum-stack
calculation. Do not repair emitted headers or impose an arbitrary stack bound.
Tests exercise actual return/throw paths and captured local calls, with and
without resource cleanup. Metadata-normalizer component validation additionally
checks the affected method with ILVerify.

The native portable path already normalizes abrupt block expressions at statement
boundaries in `LinearMethodBody`. No native metadata Reader/Writer API or image
encoding changes are needed. Modern .NET execution does not establish native
neoCLR execution.

Evidence is recorded in `artifacts/compiler-port/record-value-copy-20261210`.

Validation: 79 combined focused/adjacent checks and 4,623 C# parity checks pass;
core builds pass for net10.0 and net11.0. The nine Raven normalizer contracts and
selected-method IL verification pass. Full-library Raven integration is pending.
