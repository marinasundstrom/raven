# Collection literal defaults

Status: implemented and validated on .NET, 2026-12-03; native neoCLR construction
gaps remain documented below. This document records the replacement for the
mutable-literal marker. The language reference describes the implemented behavior.

## Decision

Remove the special `![...]` collection expression. Ordinary `[...]` continues
to use the expected type when one is available, including arrays, mutable and
immutable collections, and supported collection-builder types.

Without an expected type, use target-owned defaults:

| Target | Item literals | Key/value literals |
| --- | --- | --- |
| .NET (default target) | `System.Collections.Generic.List<T>` | `System.Collections.Generic.Dictionary<K, V>` |
| neoCLR | `System.Collections.List<T>` | `System.Collections.Map<K, V>` |

The neoCLR interfaces are intended to expose no mutation operations. They do
not guarantee immutable storage. Available implementations such as `ArrayList`
and `HashMap` may back these interfaces; immutable implementations are not a
prerequisite. On .NET the inferred types expose mutation operations. A `let`
binding prevents reassignment of the variable, not mutation of its collection.

Element/key/value inference, contextual conversions and evaluation order remain
shared language semantics. Selection of exposed and construction types belongs
to the target contract. Do not silently fall back to a different target's types
when a native runtime provider is missing.

Removal of the special marker does not remove logical negation: `![...]` may
parse as logical negation of a collection expression, with ordinary operator
binding determining validity. Named macro forms such as `name![...]` are a
separate syntax concern and must retain their existing resolution rules.

The separate `[|...|]` array form is outside this removal. An explicitly typed
array can also use ordinary `[...]`.

## Migration and validation

Update C# and Raven parser sources and generated syntax APIs together. Remove
collection-specific marker properties rather than retaining syntax-level
mutability claims whose meaning now depends on the target and expected type.
Replace marker uses in maintained sources, samples, tests, docs and website
content. Preserve intentional immutable-collection coverage using explicit types.

Test inferred symbol types and observable mutation behavior on .NET; retain
contextual array, immutable, builder, spread and comprehension coverage. Validate
native exposed/construction types separately from actual native execution.
Update syntax parity and incremental semantic tests. Existing emitted-instruction
assertions should become behavior or metadata assertions when touched.

## Runtime integration gaps observed

Read-only inspection of the neoCLR runtime sources on 2026-12-03 found that
`List<T>` currently inherits `MutableSequence<T>`, exposes `Add`, and has a writable
indexer. It must be reconciled with the selected readonly interface contract.
`Map<K,V>` already exposes a readonly surface. `HashMap` requires a comparer or
equality/hash callbacks at construction and supplies `Set` rather than the .NET
`Dictionary.Add` construction contract. Native literal construction therefore
needs an explicit runtime policy; changing metadata names alone is insufficient.

The [collection expression specification](../spec/collection-expressions.md)
now describes checked construction for both inferred and target-typed
neoCLR string maps. Other key types still need a compatible provider.
Read-only access implies no guarantee of immutable backing storage.
