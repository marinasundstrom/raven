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
