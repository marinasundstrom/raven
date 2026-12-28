# Named Int32 range refinements (neoCLR experiment)

```raven
public type Percentage = int is 0..=100
```

The declaration uses Raven’s range-pattern parser. A literal inside the bounds
can convert implicitly. A matching or narrower inclusive range on the same
local or by-value parameter also supplies evidence within the true branch.
The binder recognizes simple straight-line uses and conservatively drops
evidence across intervening effects. Widening to int needs no proof.

The prototype emits a native struct with a private integer, conversion operators
and two reserved constant fields carrying inclusive bounds. The semantic-model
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
then emits by-value method parameters and results as Int32. For example,
the storage signature for `Named(value: Percentage) -> Percentage` is
equivalent to:

```raven
[return: Raven.Experimental.Int32Range(0, 100, typeof(Percentage))]
static func Named([Raven.Experimental.Int32Range(0, 100, typeof(Percentage))] value: int) -> int => value
```

Writing `int is 0..=100` inline uses the two-argument attribute on that
slot. Importers recover the range with `Compilation.GetSignatureRange` on
the parameter or return attributes. The optional declaration is a type
identity. A plain Int32 use has neither attribute. This experimental
encoding supports inclusive Int32 intervals containing zero. Local storage,
generic arguments, refinement-based overloads and the .NET target are
outside this signature experiment.

The same opt-in lowering applies to ordinary properties. For
`var Level: Percentage { get; set; }`, the physical property, backing field
and accessors use Int32. The property row, getter return and setter value
parameter carry the named range attribute. Writing `int is 0..=100` on the
property emits the two-argument inline attribute in all three positions.
Raven uses imported property metadata when checking assignments and when a
property read supplies the evidence for another range-constrained operation.

Explicit fields use the same physical Int32 for instance and static storage.
The range attribute belongs to the field token. For `field Count: Percentage`
it contains the bounds and the declaration identity; for
`field Count: int is 0..=100` it contains only the bounds. Imported field
reads supply range evidence and ordinary assignments check it. See the neoCLR
signature fixture for reflective writes and backing-storage inspection.
