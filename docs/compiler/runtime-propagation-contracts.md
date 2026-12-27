# Alternative runtime propagation contracts

The experimental `RuntimePropagationContract` compilation option selects a carrier
protocol by assembly simple name and fully qualified interface metadata name.
Workspace builds and the language server read the same project properties:

```xml
<RavenPropagationAssemblyName>NeoCLR.CoreProbe</RavenPropagationAssemblyName>
<RavenPropagationInterfaceType>System.Propagatable`3</RavenPropagationInterfaceType>
```

With this option, postfix `?` requires exactly one matching interface.
The .NET and CLI bridge form above has three explicit arguments. The first
identifies the carrier, followed by its output and residual.

**Native neoCLR only** uses the metadata name ``System.Propagatable`2``.
Its associated members `Output` and `Residual` can appear in either order.
The compiler matches
the configured assembly and fully qualified name, then looks up the
two requirements by name. An unrelated two-parameter interface or a
missing requirement does not satisfy the contract.

Public nongeneric `TryGetOutput(out output)` and `TryGetResidual(out residual)`
return Boolean; a public static nongeneric `FromResidual(residual)` returns the carrier.
Both default discovery and configured protocols pass the residual by value.
A factory with a by-reference parameter does not satisfy this contract.
Lookup skips it and continues to look for a by-value overload. If the
configured protocol has no usable factory, postfix `?` reports RAV0023.
The compiler checks residual compatibility. Missing or partial
configuration does not silently fall back to union naming conventions.

The binder requires an implicit conversion from the operand residual to
the enclosing carrier's residual. For example, a 32-bit signed error code
can widen to a 64-bit one. The reverse requires explicit handling and reports
RAV1503 at the propagation operator. User-defined implicit conversions retain
the RAV1506 informational diagnostic. The same check applies to the residual
when returning a conditional access on `Result`. It does not convert the
whole carrier. Forced unwrap (`!`) only reads the output and never converts
a residual.

Selected-target propagation handles carrier results only. It does not synthesize
exception capture around the operand. Faults remain failures; they are not converted
into residuals. This differs from Raven's default .NET propagation lowering, which
can capture compatible exceptions. Explicit `try` syntax remains separate and is not
made portable by selecting this contract. A target importer must reject unsupported
exception handling and validate the admitted metadata/operations.

With no descriptor, existing .NET interface discovery, union conventions and exception
behavior are unchanged. Optional copies and incremental semantic reuse account for the
selection. There is no new language syntax. This is an experimental target hook, not
an automatic retargeting of arbitrary .NET programs.

Conditional access on `Result` and `Optional` binds the continuation
against a payload local. The receiver supplies the extraction methods and
getters. The mapped carrier supplies the new cases, constructors and
conversions. The binder pairs each receiver case with the instance
`TryGetValue` overload returning Boolean whose single `out` or `ref`
parameter carries that case. It compares full logical names after decoding
generic arity and current or historical carrier prefixes. For example,
`Result_Ok` and `ResultOk` can denote `Ok`, while `Okay` is a distinct case.
Custom propagation protocols still propagate before binding the member.

For union carriers, lowering and fallback emission share the same
`TryGetValue` lookup. An instance method must return Boolean and have a
single `out` parameter. An exact case wins over an open case projection
and a direct success payload. Closed type arguments participate in matching.
The compiler reads a direct payload as-is and unwraps a case only when the
accessor returned the case. Explicit output and residual methods selected
by a runtime contract bypass this lookup.

The lowerer supplies a catch clause only when the runtime policy allows
exception capture and the enclosing error case can be constructed. With
no handler, the operand initializes the carrier local directly so that
async rewriting sees the correct value across suspension. Both output
and residual extraction read that same local. A failed residual extraction
after a failed output extraction remains a compiler-generated invalid
carrier guard, leaving terminal failure handling to the target.

For a call with value arguments, the initializer rewriter saves the
receiver and earlier arguments before evaluating a propagating argument.
Grouping parentheses do not change this order. A residual skips later
arguments and the call itself. Conditional and short-circuit operands
keep the return within the selected branch. The rewriter leaves
address-sensitive calls and blocks that own disposal to their existing
lowering paths.

An expression statement that discards a propagated value still evaluates
the carrier and exits on a residual. An explicit discard skips the
success load. A contract with a logical `Void` output also skips that
load for a standalone expression, including a parenthesized one. When
a declaration splits around a propagation, fixed-address information
and the declaration's disposal scope stay with the declared local.

Conversions surrounding a propagated value apply only to the success
result. The rewritten conversion retains its checked context and nullable
suppression. For example, inside a `checked` block, `(byte)Read()?` must
check the range of a successful integer. A residual returns before the
conversion runs.

The neoCLR bridge demonstrates `Result<int, OverflowError>`, `Optional<int>` and
`Result<Void, OverflowError>` success and early residual return. Discarding a selected
Void-output propagation does not leave storage on the evaluation stack. The installed `0.1.12-neoclr.3` tools predate this feature; use a
source build of the experimental branch. Void as a type denotes a unit value; ordinary void-returning calls retain the
CLR no-result convention. The target bridge projects value-storage signatures separately.
