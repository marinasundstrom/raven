# Interface results of null-coalescing expressions

A reference `??` expression retains its bound result type even when its operands
implement multiple common interfaces. The .NET verifier may merge the operand
stack to a different shared interface if their concrete interface types reach the
join directly. The .NET expression emitter uses a local of the declared interface
result type on both paths, then loads the selected result after the join.

Evaluate the left operand once. Evaluate the right only when the left is null.
A terminal fallback does not store a nonexistent result. This preserves existing
Raven semantics and introduces no heap allocation or new language rule. Ordinary
non-interface reference results and nullable value-type paths retain their existing
emission. The expression emitter remains an unported C# owner; carry this behavior
into its eventual Raven translation.

The regression checks source interfaces with two common ancestors, a value-returning
fallback, a throwing fallback, observable evaluation counts and IL verification.
The translated Reflection.Emit adapter is the imported-interface integration case.
Its C# contracts and full component IL verification must both pass before the port
slice is committed. Evidence: `artifacts/compiler-port/interface-coalesce-20261210`.

## Interface-valued conditional expressions (2026-12-15)

The same verifier constraint applies to `if` expressions. Two concrete
classes can both implement the selected interface while the verifier
merges their stack types to `object`. A conversion after the join is
too late. The CLI expression emitter stores each completing branch in
one local of the interface type, then reads it after the join. A branch
that transfers control produces no value to store. The condition and
the selected branch each execute once.

The Raven iterator constructor selects a source or substituted method
through `MethodSymbol`. Its tests ran successfully even before the fix,
but IL verification detected the invalid join. Verify the translated
assembly as well as running its tests. Carry the typed result into the
future Raven emitter port. The portable linear path separately requires
matching branch and result types.
