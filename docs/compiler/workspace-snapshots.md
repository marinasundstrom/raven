# Workspace snapshots

A `Solution` is an immutable snapshot. Editing a project or document produces
a new solution. Call `Workspace.TryApplyChanges` with that solution to publish
it. The solution must belong to the same workspace and host services.
Applying the current instance again succeeds without raising an event.

Within one snapshot, concurrent lookups of a project or document ID return
the same object. Its parent links always lead back to that snapshot. A new
solution has its own project and document objects, even if an unchanged
document shares its text and syntax tree with the previous solution.
Compare versions to detect edits across snapshots. Use the event kind and
IDs to distinguish additions and removals, since the version helpers require
the entity to exist in both snapshots.

These guarantees concern concurrent readers of an immutable snapshot.
Hosts should coordinate edits when publishing a new current solution.

## Incremental compilation

A workspace keeps separate caches for builds and analysis. A project can reuse
a compilation when its version and the compilations of its dependencies still
match. Adding a reference to the same project ID again leaves the solution
unchanged. A reference cycle fails before a new compilation is published.

The cache publishes a compilation together with the document versions and
dependency snapshots that produced it. If rebuilding fails, the next request
compares edits with the last successful build. Removing a project drops both
cached compilations. Metadata reuse remains subject to the selected target
and runtime contracts.

## Document semantic queries

`GetSemanticModelAsync` and `GetExpandedSyntaxRootAsync` resolve a workspace
document by ID in the current solution. The syntax tree and project come
from that same snapshot. A removed document returns null even when another
file has identical content. Detached solutions use their own project settings,
references and generators. Cancellation is checked before compilation and
again before acquiring the model.

For mixed local macro files, the default model uses the consumer projection.
Pass an authored position to select the model for a macro declaration. Use
nodes from the resulting model's syntax tree for symbol queries.
