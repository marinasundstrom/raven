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

The portable path uses `LinearBodyStatements` in C# and Raven. At a statement
boundary it unwraps parentheses and required-result markers, including those
inside ordinary conversions around a return. It preserves executable conversions,
user-defined conversion boundaries and the cleanup locals of abrupt blocks.
A local initializer can move its prefix to the declaration boundary only when
the initializer has no cleanup and the variable has no fixed storage.

A value block nested in another expression can start with earlier operands
still on the stack. Before lowering its prefix, collect the labels and control
transfers in source order. Reject the first return or jump outside that block.
A jump to a later label in the same block is valid. An empty-stack statement
boundary skips this check. The trailing value is lowered separately.

No native metadata Reader/Writer API or image encoding changes are needed.
Modern .NET execution does not establish native neoCLR execution.

Evidence is recorded in `artifacts/compiler-port/record-value-copy-20261210`.

Validation: 79 combined focused/adjacent checks and 4,623 C# parity checks pass;
core builds pass for net10.0 and net11.0. The nine Raven normalizer contracts and
selected-method IL verification pass. Full-library Raven integration is pending.

## Portable binary operands

The portable planner passes the enclosing statement boundary to the left
operand of a binary expression, including a shift. A block there can return
early when evaluation starts with an empty stack. The right operand cannot
inherit that boundary because the left value is already pending. The planner
declines such an early exit so each backend can apply its own fallback policy.
This restriction concerns portable lowering, not source-language validity.

## Portable calls and array stores

At a statement boundary, the planner looks for argument blocks that could
exit the current method. It skips nested functions because their returns
belong to another body. For static calls and calls on known reference
receivers with by-value parameters, it saves the receiver and arguments
in evaluation order. Each argument can then start with an empty stack.
The planner does not copy managed references or value-type receivers into
ordinary value slots.

For an array store, evaluate the receiver and index once. Save the index
first because it is on top of the stack. Evaluate and save the value, then
reload the receiver, index and value in that order. This lets a value block
exit without leaving either earlier operand on the stack.
