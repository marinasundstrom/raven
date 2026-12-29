# Scripting infrastructure

## Decision

Raven will provide its own scripting infrastructure in
`Raven.CodeAnalysis`. Its public shape should follow the useful parts of the
Roslyn scripting model, but Raven will not depend on either the Dynamic Language
Runtime or `Microsoft.CodeAnalysis.Scripting`.

The DLR hosting APIs solve a different problem: hosting languages implemented
on the DLR and providing dynamic object interoperability. Raven is a statically
compiled .NET language and does not use the DLR execution model.

Roslyn's scripting API is a closer architectural reference. It models an
immutable script, a chain of submissions, execution state, options, globals,
and a result. However, it is not an external language-provider contract. Its
language bridge (`ScriptCompiler`), script builder, and script constructors are
internal. C# and Visual Basic enter through implementation-owned factories.
Raven therefore cannot plug its compiler into that package without depending on
Roslyn internals or copying implementation details that should remain under
Raven's control.

Relevant Roslyn references:

- [`Script` and `Script<T>`](https://github.com/dotnet/roslyn/blob/main/src/Scripting/Core/Script.cs)
- [`ScriptState` and `ScriptState<T>`](https://github.com/dotnet/roslyn/blob/main/src/Scripting/Core/ScriptState.cs)
- [`ScriptOptions`](https://github.com/dotnet/roslyn/blob/main/src/Scripting/Core/ScriptOptions.cs)
- [C# submission creation](https://github.com/dotnet/roslyn/blob/main/src/Scripting/CSharp/CSharpScriptCompiler.cs)
- [compiler-level script compilation information](https://github.com/dotnet/roslyn/blob/main/src/Compilers/Core/Portable/Compilation/ScriptCompilationInfo.cs)
- [submission member lookup](https://github.com/dotnet/roslyn/blob/main/src/Compilers/CSharp/Portable/Binder/InSubmissionClassBinder.cs)
- [cross-submission storage](https://github.com/dotnet/roslyn/blob/main/src/Compilers/CSharp/Portable/Lowering/SynthesizedSubmissionFields.cs)
- [cross-submission reference lowering](https://github.com/dotnet/roslyn/blob/main/src/Compilers/CSharp/Portable/Lowering/LocalRewriter/LocalRewriter_PreviousSubmissionReference.cs)

## Architectural boundary

The scripting API belongs in `Raven.CodeAnalysis`, beside the compiler APIs it
coordinates. The `rvn` tool is a host and consumer of that API. It should not
be the implementation boundary for compilation or submission state.

The initial public model should contain Raven-owned equivalents of these
concepts:

- `RavenScript` as the language-specific factory and convenience API;
- `Script` and `Script<T>` as immutable source plus continuation objects;
- `ScriptOptions` for references, imports, source resolution, target framework,
  diagnostics, and execution-related compiler options;
- `ScriptState` and `ScriptState<T>` for the successfully executed submission
  chain, variables, return value, and a captured runtime exception when the host
  requests that behavior;
- `ScriptVariable` for host inspection of declared submission variables;
- `ScriptRunner<T>` as a reusable compiled executor delegate;
- an injectable assembly-loading service owned by the host layer.

These names are provisional until the first API slice is reviewed. The
important contract is the separation between immutable compilation input,
compiled submission, and mutable execution state.

## Compiler support

A real interactive session cannot be implemented by repeatedly compiling and
running a cumulative source file. Doing so would rerun earlier side effects.
Compiling every input independently would instead lose earlier declarations and
values.

Raven needs compiler-level submission support with these properties:

1. A submission compilation records its previous submission compilation.
2. Declarations from previous submissions participate in binding.
3. Each new submission emits only its own executable body and storage.
4. The emitted submission can access prior submission storage.
5. The trailing expression can produce a typed result.
6. Syntax APIs can distinguish complete, incomplete, and invalid submissions so
   the REPL can request continuation lines without guessing from diagnostics.
7. One-shot compilation remains independent and authoritative.

This likely requires a Raven equivalent of `ScriptCompilationInfo`, plus a
`Compilation.CreateScriptCompilation` or `CreateSubmissionCompilation` factory.
Submission-specific state must be compilation-owned rather than added to normal
project or language-server workspace state.

Previous declarations enter executable binding through a dedicated
`SubmissionBinder`. They are intentionally not copied into `TopLevelBinder`'s
local and function tables: the current top-level method does not own them, and
later emission must access them through persistent submission storage. A
submission chain is also one logical internal-access domain, while file-scoped
declarations remain file-scoped.

This mirrors Roslyn's separation of responsibilities without copying its
implementation. Roslyn's `InSubmissionClassBinder` searches the members of the
current and previous submission classes. Its lowering then creates receiver
fields for referenced earlier submissions. Raven uses a different but similarly
compiler-owned split: persistent variables use typed runtime cells, while
functions and types use ordinary emitted metadata references.

The first executable representation uses typed state cells. Each submission
variable has a stable slot, the declaring submission stores its value after
initialization or assignment, and later submissions load and update that slot
through `SubmissionRuntime`. The runtime scope is ambient and async-flow-aware,
and is entered and owned by the `ScriptState` host API. All related
code-generation hooks are gated by `Compilation.IsSubmission`; ordinary
top-level programs continue to use normal locals exclusively.

This cell representation proves continuation semantics without rerunning prior
side effects. Functions and user-defined types cross the submission boundary
through real emitted metadata references. The compilation supplies earlier
state, reference resolution and current declarations through `SubmissionServices`.
`SubmissionCompilationState` publishes visible declarations and the slot count
together. Shadowing allocates a new slot and preserves earlier storage.
`SubmissionCodeGenerator` owns the runtime cell bridge.

When resolving a function in a previous submission’s emitted assembly,
the compiler compares arity, parameter passing modes and parameter types.
The comparison follows generic arguments, array ranks and element types,
and the containing namespace or type. For example, two overloads taking
`List<int>` and `List<string>` remain distinct in later submissions.

The declaration projection is sourced from
`SemanticModel.GetSubmissionDeclarations()`, which establishes authoritative
top-level binding before returning persistent locals and top-level functions.
Executable global statements and declared top-level members remain separate
compiler concepts; submission state does not infer declarations by scanning
the execution-only global-statement collection.

Default top-level functions and types in a submission are emitted publicly so a
later submission assembly can reference them through ordinary CLR metadata.
This affects submission compilations only; regular project accessibility is
unchanged.

## Execution model

`Script.RunAsync` executes a chain from its beginning. Continuing an already
executed `ScriptState` executes only the new submission and returns a new state.
`rvn eval` creates and runs one script. `rvn repl` retains the latest successful
state and continues from it.

Only the latest successful state can continue the chain. A compilation failure
or cancellation before execution leaves that state available for another
attempt. Disposing any state closes the session for every state in the chain.

### Session isolation (.NET only)

Before metadata setup, each continuation receives an immutable snapshot of the
assemblies loaded by earlier successful submissions. The host resolves these
assemblies from that snapshot and keeps their paths out of process-wide caches.
This prevents unrelated runtime compilations from referencing a temporary
file that another session can delete. A failed submission never publishes
an assembly into the snapshot.

The .NET host writes the metadata reference and rewinds the same emission
stream to load executable code into the session's collectible load context.
A synchronous exception raised through reflection is rethrown with its original
stack. An asynchronous entry point is awaited before the result is read.

Compilation diagnostics and runtime failures remain distinct.

- compilation produces ordinary Raven diagnostics and does not start execution
  when errors are present;
- runtime exceptions normally propagate, with an opt-in host policy for
  capturing them in the resulting state;
- cancellation is accepted by compile and execute APIs;
- output formatting belongs to the host, not the compiler API.

`ScriptExecutionSession` abstracts the runtime mechanism behind the public
`RavenScript`, `Script`, `ScriptOptions`, and `ScriptState` APIs. It owns indexed
variable storage, sequential execution, emitted reference files, and a
collectible `AssemblyLoadContext`. Disposing a state releases the entire chain;
the load context is not a security boundary and unload remains cooperative.
The host mechanism stays internal so it can evolve without leaking runtime
loader details into compiler APIs.

On .NET, `ScriptOptions.Default` takes a snapshot of platform and loaded
assembly paths. Each submission rechecks those paths before compilation.
A temporary assembly that has disappeared since discovery is omitted from
the submission without modifying the options. The .NET loader also handles
deletion between this check and the actual metadata read. It skips only a
discovered reference whose path is missing when a file or directory lookup
fails. Explicit file references keep the normal load behavior. The internal
discovery flag does not change path equality or hashing.

References supplied through
`AddReferences` remain in caller order, including duplicates and missing
files. Hosts must keep explicitly supplied files available while in use.

Each submission also includes the standard generated Raven prelude as a
separate syntax tree. This gives scripts and the REPL the same common namespace,
LINQ extension, `Result`, and `Optional` imports as a regular Raven project while
preserving source locations in the user's submission.

For a submission ending in a value-producing expression, `TopLevelBinder`
routes that expression to a compiler-owned `SubmissionResultSymbol`.
`SubmissionCodeGenerator` stores the typed value in the active execution
context, and `ScriptState` exposes it through `HasReturnValue` and
`ReturnValue`. Unit-producing statements leave `HasReturnValue` false. This
policy is gated by `Compilation.IsSubmission`, so normal top-level programs
continue to discard expression-statement values exactly as before.

Top-level functions in a submission are stable namespace members even when the
same submission also contains executable statements. Their binders receive a
submission-state parent, so functions declared in later submissions can read
variables from earlier submissions. A variable and a function declared in the
same submission do not yet form a capture relationship; supporting that shape
requires predeclared current-submission storage rather than a lexical-local
fallback.

## Submission completeness

`SyntaxTree.GetSubmissionCompleteness()` is the first compiler-facing scripting
API. It applies to syntax trees parsed with `SourceCodeKind.Script` or
`SourceCodeKind.Interactive` and returns one of three results:

- `Complete` for syntactically valid input that is ready to compile;
- `Incomplete` when the final construct needs more input, such as an open block,
  missing operand, unterminated literal or comment, or unmatched `#if`;
- `Invalid` when the input is complete but contains syntax errors.

This lets an interactive host request continuation lines only for `Incomplete`.
Both `Complete` and `Invalid` are final submissions: the former proceeds to
compilation and the latter reports parser diagnostics immediately.

## CLI preparation

The current `rvn` file runner shells out to `rvnc --run`, while project commands
delegate to the .NET SDK. Those behaviors remain valid during the transition,
but they are now isolated behind command-specific classes rather than embedded
in the CLI entry point.

The scripting engine is now consumed by `rvn eval` and `rvn repl`:

- `eval` executes one string submission and prints its trailing value;
- `repl` retains the latest successful `ScriptState`, uses submission
  completeness for multiline input, and supports load/reset/reference/help/quit
  commands;
- `FileApplicationCommand` may later consume the one-shot script runner instead
  of constructing the compiler-driver process directly;
- project `build`, `run`, and `clean` remain SDK operations and do not need to
  flow through the scripting engine.

## Delivery slices

1. Introduce script syntax/completeness classification and focused parser tests.
   This slice is implemented by `SyntaxTree.GetSubmissionCompleteness()`.
2. Add compiler submission chaining and a dedicated submission binder, with
   semantic tests proving that declarations from a previous submission bind in
   the next one. Implemented together with typed runtime variable storage and
   emitted references for functions and types.
3. Add `RavenScript`, `Script`, `ScriptOptions`, and `ScriptState` over those
   compiler primitives. Implemented with continuation execution and explicit
   lifetime management.
4. Capture and expose a typed trailing-expression result. Implemented through
   a compiler-owned result destination and the submission runtime bridge.
5. Implement `rvn eval` as the first CLI consumer. Implemented.
6. Add reset/unload behavior and `rvn repl`. The MVP is implemented with
   explicit state disposal and reset; collectible-unload observability remains
   follow-up coverage.

The public API should be introduced incrementally with each working compiler
slice. Avoid publishing placeholder interfaces whose required state and
lifetime rules have not yet been proved by execution tests.
