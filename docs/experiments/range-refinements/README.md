# Named integer range refinements (neoCLR experiment)

```raven
public type Percentage = int is 0..=100
```

This experiment runs in the C# bootstrap compiler targeting neoCLR. The
Raven-written compiler does not implement it. On .NET the bootstrap compiler
reports `RAVX101` for the declaration. The `RangeRefinementTests` suite also
checks that adding a syntax tree keeps exactly one generated declaration for
each refinement and nominal callable.

The declaration uses Raven’s range-pattern parser. A literal inside the bounds
can convert implicitly. A matching or narrower inclusive range on the same
local or by-value parameter also supplies evidence within the true branch.
The binder recognizes simple straight-line uses and conservatively drops
evidence across intervening effects. Extracting the integer from a named refinement requires a cast such as `(int)percentage`.

The prototype emits a native struct with a private integer, conversion operators
and reserved constant fields carrying inclusive bounds. The semantic-model
probe resolves the consumer’s annotation and the library method’s parameter
to the same imported type, then calls `Compilation.GetInt32RangeRefinement`.
This experimental convention does not authenticate metadata or establish a
structural identity. The guarded conversion also protects callers outside the
tested source forms. Ranges must contain zero because native structs can be
default-initialized. There is no new runtime contract setting or .NET encoding.

Build the native compiler with `NeoClrMetadataProject` pointing to neoCLR’s
`NeoCLR.Metadata.Experimental.csproj`. Build the probe with
`dotnet build probe/Probe.csproj -p:Driver=/absolute/path/to/compiler-directory`
from this directory. The corresponding neoCLR
`docs/experiments/range-refinements/verify.py` fixture runs separate compilation,
semantic import, negative diagnostics, interpreter and JIT checks.

## Named and inline method signatures

On the experiment branch, a native project build can set
`RAVEN_EXPERIMENT_RANGE_SIGNATURES=1` and reference the experiment's
`RangeMetadata` assembly. Raven checks the source using the range proof pass,
then emits the underlying integer in by-value signatures, properties and explicit fields.
For `Named(value: Percentage) -> Percentage`, the storage signature is equivalent to

```raven
[return: Raven.Experimental.RefinementValidator(typeof(Percentage), true, "0", "100")]
static func Named([Raven.Experimental.RefinementValidator(typeof(Percentage), true, "0", "100")] value: int) -> int => value
```

The logical semantic model projects the named type on imported fields, properties,
parameters and returns. In source-facing displays the intended signature is
`Named(value: Percentage) -> Percentage`. A declaration hover should expand
`type Percentage = int is 0..=100`, and an inline range should retain its
authored form. Editor rendering is a separate qualification.

The first attribute argument identifies the owner of the generated static method
`Validate(value: int) -> bool`. A `long` refinement has a validator accepting
`long`. For an inline declaration, Raven synthesizes the owner and records
`false` for the named flag. The last two arguments describe the interval to
Raven when it imports a signature. Reflection needs only the validator identity.

A property carries the contract on its own row, its getter return and its setter
parameter. An explicit field carries it on its field token. Obtaining a
writable reference to a refined field would bypass its assignment proof,
so Raven rejects taking its address or passing it by writable reference.
Generic arguments, overloads distinguished by refinements and .NET lowering
remain outside this native experiment.
