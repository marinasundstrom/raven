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
