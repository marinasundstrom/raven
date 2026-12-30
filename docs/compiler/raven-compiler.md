# `rvn` and `rvnc`

`rvnc` is the compiler driver used by MSBuild and other build hosts. It keeps to
compiler inputs and outputs: source/project inputs, references, framework
selection, and assembly emission.

`rvn` is the frontend tool. It owns scaffolding and internal development views,
using the shared compiler workspace setup from `Raven.Compiler.Core`.
It also runs a source file as an isolated file-based application. Project
application builds use the .NET SDK surface: `dotnet build` and
`dotnet run --project`.

## Usage

```bash
rvnc [compiler-options] <source-files|project-file.rvnproj>
rvn <file.rvn> [application-args]
rvn build [project-file.rvnproj] [dotnet-build-options]
rvn run <file.rvn> [compiler-options] [-- application-args]
rvn run [project-file.rvnproj] [dotnet-run-options] [-- application-args]
rvn clean [project-file.rvnproj] [dotnet-clean-options]
rvn doctor
rvn dev <syntax|dump|macros|binders|bound-tree|symbols|quote> [options] <source-files|project-file.rvnproj>
rvn init [console|classlib|web|browser|nano] [--name <project-name>] [--framework <tfm>] [--type <template>] [--force]
rvn --version
rvnc --version
```

For repository development, load local shell helpers after building:

```bash
source scripts/raven-env.sh
```

The helpers define `rvn` and `rvnc` for the current terminal session. Set
`RAVEN_CONFIGURATION` or `RAVEN_FRAMEWORK` before sourcing to use a different
build output.

## Development Environment Setup

During source development there are several supported ways to run the tools:

1. Direct `dotnet run` invocations. This requires no shell aliases and always
   builds the selected project before execution:

   ```bash
   dotnet run -f net10.0 --project src/Raven -- dev syntax path/to/file.rvn
   dotnet run -f net10.0 --project src/Raven.Compiler -- path/to/file.rvn -o /tmp/app.dll
   ```

2. Repository development environment. Build the complete tool and editor
   environment, then open a child terminal that resolves Raven commands and SDK
   paths from the checkout:

   ```bash
   scripts/build-development-environment.sh
   scripts/development-shell.sh
   rvn dev bound-tree path/to/file.rvn
   rvnc path/to/file.rvn -o /tmp/app.dll
   ```

   Exiting the child shell returns to the installed toolchain. No shell profile,
   installed SDK, or persistent environment variable is changed. To activate an
   existing Bash or Zsh session instead, source `scripts/raven-env.sh`; use
   `raven-env-info` to inspect the selected paths and `deactivate-raven` to
   restore the previous environment.

   The matching VS Code commands are:

   ```bash
   # Installed extension with repository SDK and language-server binaries.
   scripts/code-development.sh .

   # Built repository extension in an isolated Extension Development Host.
   scripts/code-extension-development.sh .
   ```

3. Application builds. Use the .NET SDK surface for project-based apps:

   ```bash
   dotnet build path/to/App.rvnproj
   dotnet run --project path/to/App.rvnproj
   ```

   `rvn build`, `rvn run`, and `rvn clean` are convenience commands over that
   same SDK workflow:

   ```bash
   rvn build path/to/App.rvnproj
   rvn run path/to/App.rvnproj
   rvn clean path/to/App.rvnproj
   ```

   In this repository, `Directory.Build.props` wires `.rvnproj` projects to the
   local Raven language targets. External source checkouts can set
   `LanguageTargets` and `RavenCompilerHost` explicitly until Raven ships as a
   packaged SDK/build asset.

4. SDK selection. For `net11.0` samples and projects, use a project-local
   `global.json` that selects an SDK with `net11.0` targeting support. The .NET
   CLI chooses the highest installed SDK by default, which may still be too old
   for a future target framework.

The distribution shape should make these repo-relative paths unnecessary:
package `rvn`, `rvnc`, `Raven.LanguageServer`, Raven MSBuild assets, and
`Raven.Core` together so projects can build with ordinary `dotnet build` and
editors can discover the same SDK root.

## `rvnc` Options

- `--framework <tfm>` &ndash; target framework (e.g. `net8.0`)
- `--no-framework-references` &ndash; do not add the default .NET targeting-pack
  references for standalone or project compilation
- `--target-core-library <path>` &ndash; add the supplied core library as a
  reference and retarget emitted core type scopes to its assembly identity
- `--refs <path>` &ndash; additional metadata reference (repeatable)
- `--define <symbols>`, `-define <symbols>` &ndash; add conditional-compilation
  symbols; repeat the option or separate symbols with commas or semicolons
- `--constant <name=value>` &ndash; supply or override a typed `extern const`;
  repeat the option for multiple values
- `--constant-overrides <base64-json>` &ndash; supply build-tool overrides as a
  Base64-encoded JSON object; these values take precedence over every
  `--constant` value regardless of argument order
- `-o <path>` &ndash; output path (`.rvn`/legacy `.rav` inputs: assembly file path; `.rvnproj` inputs: output directory path)
- `--runtime-async` &ndash; force .NET 11 runtime-async emission for async methods (`Async` method impl flag + `AsyncHelpers.Await` calls when available)
- `--no-runtime-async` &ndash; disable runtime-async emission and keep classic awaiter pattern/state-machine lowering
- `--global-statements` &ndash; enable top-level/global statements (default)
- `--no-global-statements` &ndash; disable top-level/global statements
- `--namespace-members` &ndash; enable namespace-level `func` and `const` declarations (default)
- `--no-namespace-members` &ndash; disable namespace-level `func` and `const` declarations
- `--namespace-member-imports` &ndash; enable namespace lookup/completion promotion from `[TopLevel]` containers (default)
- `--no-namespace-member-imports` &ndash; disable namespace lookup/completion promotion from `[TopLevel]` containers
- `--returned-value-handling <default|full|none|info|warning|error>` &ndash; configure the
  full mode of the built-in unused-result analyzer (`RAV9034`); project files control analyzer mode, while
  `.editorconfig` controls severity
- `--force-returned-value-handling` &ndash; shorthand for treating returned values that are not
  handled as errors
- `--no-docs` &ndash; suppress automatic project XML/Markdown documentation, even when enabled in the project; cannot be combined with explicit documentation output
- `--no-emit` &ndash; analyze only; skip assembly emission
- `-h`, `--help` &ndash; show help

Alternative managed runtimes can provide an explicit reference closure instead
of inheriting the compiler host's .NET targeting pack. For example:

```bash
rvnc \
  --no-framework-references \
  --target-core-library path/to/mscorlib.dll \
  --refs path/to/Target.Library.dll \
  --emit-core-types-only \
  app.rvn \
  -o app.dll
```

These switches control Raven's managed assembly emission. Any target-specific
validation, conversion, packaging, or deployment step still runs afterward.
See [Target platforms](target-platforms.md) for the current support levels.

Nullability is enforced from Raven's static type model. Nullable storage is not
implicitly refined by branches; use a typed pattern binding to obtain a
non-null value. See [Nullability and absence](../lang/nullability.md) for the
complete model and the role of `Optional<T>`.

## `rvn dev`

`rvn dev` hosts internal debug views outside the compiler binary:

- `rvn dev syntax [flat|group|json] [--syntax-view authored|expanded] <input>`
  &ndash; print the authored or fully macro-expanded syntax tree. JSON mode
  includes the corresponding complete source text and structured
  node/token/trivia data for editor tooling.
- `rvn dev dump [plain|pretty] <input>` &ndash; dump source syntax view
- `rvn dev macros [original|expanded|both] <input>` &ndash; dump macro source views
- `rvn dev binders <input>` &ndash; print binder tree
- `rvn dev bound-tree [original|lowered|both] <input>` &ndash; print binder and bound tree
- `rvn dev symbols [list|hierarchy] <input>` &ndash; inspect symbols
- `rvn dev quote <input>` &ndash; print Raven SyntaxFactory-style tree construction code

`RavenQuoter` emits Raven source by default. API callers can select the legacy
C# rendering with `RavenQuoterOptions.OutputLanguage`.

## File-based applications and project commands

Run a single source file without creating a project:

```bash
rvn run app.rvn
rvn run app.rvn -- first second
rvn app.rvn first second
```

Arguments after `--` belong to the application. Compiler options, such as
`--framework`, occur before the separator. The source uses normal Raven
compilation and execution semantics; generated artifacts live in an isolated
temporary directory and are removed when execution finishes.

An executable file may use the portable `#!/usr/bin/env rvn` shebang and run
directly on Unix-like systems:

```bash
chmod +x app.rvn
./app.rvn first second
```

Project commands remain frontend conveniences over the .NET SDK workflow:

- `rvn build [project.rvnproj] [--constant NAME=VALUE] [dotnet-build-options]`
  runs `dotnet build`
- `rvn run [project.rvnproj] [--constant NAME=VALUE] [dotnet-run-options]
  [-- application-args]` runs
  `dotnet run --project`
- `rvn clean [project.rvnproj] [dotnet-clean-options]` runs `dotnet clean`

When the project path is omitted, `rvn` uses the single `.rvnproj` file in the
current directory. MSBuild owns restore, NuGet/package resolution, project
references, and language target selection for project inputs.

`--constant` is repeatable. When the project also supplies the same external
constant, the command-line value wins.

## Init command

Use `init` to scaffold a `.rvnproj` project in the current directory:

```bash
rvn init
```

Generated files:

- `<CurrentDirectoryName>.rvnproj`
- `src/Main.rvn` (`src/Library.rvn` for class libraries)
- `bin/.gitkeep`

Console projects use an explicit `func Main()` entry point. Class-library
scaffolds contain a declaration instead of executable file-scope code.

Useful init options:

- `--name <project-name>` &ndash; override generated project and assembly name
- `--framework <tfm>` &ndash; set `TargetFramework` in the generated project file
- `console|classlib|web|browser|nano` &ndash; select the scaffold type (`console` default)
- `--type <template>` &ndash; compatibility alias for selecting the scaffold type
- `--list` &ndash; list all available scaffold types
- `--force` &ndash; overwrite scaffold files if they already exist

When no framework is specified the compiler defaults to the newest installed
framework. The browser scaffold uses the stable `net10.0` WebAssembly
toolchain, and the nanoFramework scaffold defaults to `netnano1.0`. The browser
scaffold also creates `wwwroot` and the WebAssembly runtime
configuration; the `dotnet new` template adds browser launch settings. See
[Browser WebAssembly applications](browser-wasm.md).

The canonical scaffold files are also shipped in the `Raven.Templates` NuGet
package for `dotnet new raven-console`, `raven-classlib`, `raven-web`,
`raven-browser`, and `raven-nano`. Both template channels pin the matching
Raven SDK package in the generated project so it builds directly through the
normal .NET CLI. The Web scaffold selects `Raven.Sdk.Web`; other desktop
scaffolds select `Raven.Sdk`.

## Lambda overload resolution

When overload resolution tries another delegate type, the binder reuses the
parameter syntax and symbol arrays from the initial lambda binding. The
`BoundUnboundFunctionExpression` also retains candidate delegates and deferred
parameter inference diagnostics. Replaying a candidate can use the original
parameter defaults without repeating validation. If inference fails, RAV2200
still identifies the original parameter and source location.

## Lowering visitor

`LowerBlock` handles a method or lambda body. `LowerStatement` also accepts
a block, but leaves its trailing expression as a statement. Only the body
entry point promotes eligible trailing values to returns. Both paths handle
iterator bodies before structural rewriting. `LowerExpression` runs the same
visitor for standalone expressions. Nested functions enter lowering with
their own symbol and return type.

All three entry points remove omitted conditional calls before rewriting
their arguments. After visiting the body, the shared final step performs
scope-exit cleanup when required and then runs the optimizer. The return
visitor completes an async builder only for its own state machine’s
`MoveNext`, including a constructed generic machine.

Each lowering visitor owns its label and temporary counters. The source
compilation supplies `LoweringContext`, which extends `UseLoweringServices`
and provides canonical unit, null and error types through `BoundNodeTypeProvider`.
Calls and patterns use those types directly.
The ordinary visitor receives the configured trace sink. Late portable loop
planning uses the same types with tracing disabled and skips owners without
a source assembly.

The visitor delegates expression rewrites to the individual lowering
components. They visit nested expressions through the same visitor, so a
dictionary entry, for example, applies the same conditional-call rules as
a standalone expression. The visitor obtains its lowering context
from the source assembly’s services. The compiler host supplies target types,
operator classification and runtime contracts through this interface.

### Blocks and resource cleanup

The visitor uses the context’s operator services for initializer conversions
and propagation. Captured indexer inputs execute once in source order before
the assignment. A propagating local assignment keeps the failure return
outside the write. Lock lowering uses the target’s monitor methods and
preserves the original node when binding has already reported missing methods.

Block lowering consults the runtime disposal contract. With exception
handling enabled, a `use` declaration can require cleanup even if its
initializer is unchanged. With exception handling disabled, scope-exit
cleanup runs after control-flow lowering and before optimization. Both
paths preserve the block’s scope flag.

### Match failure handling

A guarded final arm can fail its guard. Both statement and expression
lowering keep a failure path unless the final arm unconditionally matches.
The lowering context supplies the failure type. When a parameterless
instance constructor is available, the .NET path constructs
`InvalidOperationException`. Otherwise it retains a default exception
operand. Both forms carry the same compiler-failure marker, which the
neoCLR backend maps to terminal `Fail`. Ordinary user throws do not
receive this marker.

### Loop control and portable planning

The loop visitor tracks the innermost transfer targets and restores them
after visiting each body. A retained `for` handles its own unlabelled
`break` and `continue` while named transfers can still reach an outer loop.
Expression transfers in a retained loop become statement transfers inside
a block expression so the emitter can resolve the loop labels.

`LoweringContext` supplies the operator, disposal, iteration and trace
services for loop expansion. Ordinary .NET lowering retains array and range
loops. The portable planner expands supported forms only when enabled and
leaves nested functions for their own pass. Disposable enumerators need
scope-exit planning before cleanup runs. The late enumeration fallback
expands without introducing another disposal scope.

## Function expression lowering

Lower a lambda body under its own symbol when available. For block bodies,
pass the scope flag and locals requiring disposal to statement lowering and
use the returned block’s scope and disposal state when rebuilding the expression.
Keep the original lambda if its body is unchanged. When replacing the body,
retain the captures, candidate delegates and original binding inputs for replay.

## .NET 11 runtime-async

When the project target framework is `net11.0` (or newer), Raven auto-enables runtime-async emission. The target framework's reference assemblies are the authority: Raven only uses runtime async when the target corlib exposes the complete `System.Runtime.CompilerServices.AsyncHelpers` contract, including the runtime entry-point handlers. Earlier frameworks may contain an experimental form of the type without that complete contract.

- Async methods are emitted with the async method-impl flag.
- Await sites are emitted as `System.Runtime.CompilerServices.AsyncHelpers.Await(...)` when the target runtime surface exposes that API.
- Other awaitable patterns use `UnsafeAwaitAwaiter<TAwaiter>` or `AwaitAwaiter<TAwaiter>` after their `IsCompleted` check, matching the runtime suspension protocol.
- Async state-machine synthesis is skipped in this mode.

The distributed compiler host targets .NET 11. If you run the compiler driver from source via `dotnet run`, use its `net11.0` target as well:

```bash
dotnet run -f net11.0 --project src/Raven.Compiler --property WarningLevel=0 -- path/to/App.rvnproj
```

If you build or run a `net11.0` `.rvnproj` through MSBuild (`dotnet build` or
`dotnet run --project`), the selected .NET SDK must support `net11.0`. Use a
project-local `global.json` when the machine has multiple SDK bands installed.

Sample project:

- `samples/projects/runtime-async-net11/README.md`

### Classic lowering vs runtime-async

Methods and lambdas share the `AsyncLowerer` pipeline. The compilation
provides `AsyncLoweringServices` for policy, type lookup, state-machine
creation and general lowering. The pipeline expands `await for` before
checking for suspension and reuses blocks whose statements are unchanged.
Method kickoff uses the current parameter symbols after rebinding. Lambda
kickoff uses the selected machine’s method and respects an explicit receiver.
Repeated rewrites reuse the prepared machine bodies.

Both paths use `AsyncBodyPreparation` to remove omitted calls, prepare loops
and expose control flow from matches and propagation before planning suspension.
Each lowered expression gets distinct branch labels. A label without a
declaring symbol inherits the enclosing method or lambda. For eager binary
operators, the left operand is saved before the right operand can suspend. Logical `&&`
and `||` retain short-circuit evaluation. Runtime async can expand `use` scopes
during preparation. Classic lowering keeps them until await rewriting.

Classic async lowering (runtime-async off):

- Raven synthesizes async state-machine types and rewrites `await` into explicit awaiter calls.
- Await-containing `catch` and `finally` handlers are normalized into resumable
  ordinary blocks before state-machine generation. Pending returns, branches,
  and exceptions are restored after every handler suspension completes.
- In classic .NET state machines, resuming inside nested `try` blocks enters
  each protected region from the outside before jumping to the resume label.
  Inserting these branches preserves statement and expression block scopes
  and their disposal locals.
- `AsyncKickoffLowering` initializes the state machine and starts execution.
  Heap state machines capture the receiver, when present, followed by the
  parameters in declaration order in their constructor. Value-type machines
  receive those fields directly. Both paths use the builder for the calling
  method, which can differ from the builder inside a generic state machine.
- `AsyncMoveNextBody` assembles classic .NET dispatch and completion. When
  a `use` declaration survives await rewriting, general lowering expands it
  before resume points are placed. A deferred completion runs outside the
  source scopes. The state-machine service controls exception capture.
- Classic .NET async lowering stores locals that survive suspension in
  state-machine fields. It evaluates initializers in declaration order even
  when only some locals move to fields. Rewriting an ordinary initializer
  preserves its fixed-address and pinning information.
- In classic .NET async methods, a return in statement or expression
  position evaluates its value before publishing completion. When cleanup
  must run first, both forms branch to the same completion label. A jump
  disposes hoisted resources only for scopes it leaves. Turning a block
  expression into a statement or return keeps its scope and disposal locals.
- Classic .NET async lowering rewrites catch patterns and `when` guards
  using the same state-machine storage as the handler body. For a `try`
  expression, lowering records the suspension count before visiting the
  operand. Only an operand that adds a suspension needs a new protected
  region. Its resume points enter the enclosing regions in source order,
  and its block retains its scope and disposal locals.
- Each classic .NET suspension records a resume label and its enclosing
  protected regions. The builder signature determines whether the awaiter
  and state machine are passed by reference. A heap machine uses a local
  when the builder needs its address. On resumption, the compiler copies
  the awaiter into a local and clears the field before checking cancellation
  or calling `GetResult`. A throwing awaiter therefore leaves no stale
  reference in that field.
- Classic .NET async lowering visits expression lists before building the
  resume dispatch table. Rewriting an operand preserves checked conversions
  and nullable suppression. Construction visits the receiver, arguments and
  initializer entries in order. Expression blocks keep their original scope
  and disposal locals.
- Classic .NET async methods and iterators rewrite the match input, then
  each arm’s pattern, guard and result in source order. Expressions inside
  patterns, including dictionary keys and range bounds, read the same
  state-machine fields as ordinary expressions. Unchanged arms are reused.
- When a call after suspension takes the address of a value parameter or
  hoisted local, classic .NET async lowering uses the same state-machine
  field as a read. For example, passing `&input` to an `in` parameter
  does not require the generated `MoveNext` method to have an `input`
  parameter. A member address and its storage share one rewritten receiver.
- Classic .NET async lowering maps state-machine type parameters back to
  the original method through the generated bound-tree visitor. It preserves
  the payload local, propagation reason and conditional-call flag. When an
  extension receiver already occupies the first argument of a complete call,
  lowering visits it once. A separate argument can still refer to the same
  value as the receiver.
- The classic .NET async closure rewriter preserves explicit field receivers
  and static accesses. When a lambda captures `self`, the state machine holds
  the closure frame. The emitter loads the original receiver from that frame
  before reading its members. The rewriter recognizes the compiler's
  `<name>__ordinal` capture names for locals and parameters. A backing field such as
  `<Value>k__BackingField` does not allocate a new state-machine field.
- For .NET async iterators, the generated async state machine captures the
  iterator instance. Implicit reads and writes of iterator fields use
  that capture, including address loads for value-type parameters such as
  `CancellationToken` in a loop condition.
  An explicit receiver still selects its original instance, and a static field
  has no receiver. Rewriting preserves the receiver address requirement.
- Generated IL uses `GetAwaiter` / `GetResult` patterns from compiler-generated machinery.
- Async return types in this mode include `Task`, `Task<T>`, `ValueTask`, and `ValueTask<T>`.

What this leaves on the compiler side:

- Async correctness depends on Raven maintaining a full custom state-machine rewriter.
- New await shapes require additional compiler-side lowering/emission work.
- Async lowering bugs surface as compiler-emission complexity (for example around nested async constructs).

What runtime-async fills:

- Raven marks async methods with runtime async metadata and emits `AsyncHelpers.Await(...)` calls.
- It shares the same exception-handler normalization as classic lowering, so
  single or repeated awaits in `catch` and `finally` preserve the same behavior
  without synthesizing a Raven state-machine type. Before suspension, both
  paths record returns and jumps leaving the protected block. A conditional
  jump records an exit only when taken. Jumps to labels inside the block stay
  local. The pending transfer resumes after the awaited `finally` completes.
  When the lowerer adds a completion path, it preserves the enclosing block’s
  scope and disposal locals. For a bare rethrow in a suspending handler, it
  captures the original exception before evaluating the catch guard.
- Disposal follows the callable that declares the resource. When a synchronous
  lambda declares `use` inside an async method, the lambda calls `Dispose`
  even if both the resource and the enclosing method support asynchronous
  disposal. The enclosing method can still await its own `DisposeAsync` calls.
- `Task` and `Task<int>` entry points are bootstrapped with `AsyncHelpers.HandleAsyncEntryPoint(...)` when targeting a .NET 11 runtime surface that exposes it.
- .NET 11 runtime provides the core async suspension/resume machinery, reducing compiler-generated state-machine complexity.
- Await support for core BCL shapes is now direct (`Task`, `Task<T>`, `ValueTask`, `ValueTask<T>`, and configured awaitables).

Current limitations:

- The distributed compiler host must run on .NET 11. Source builds should likewise use `dotnet run -f net11.0 ...` when compiling a `net11.0` target.
- A target framework without the complete runtime-async contract, such as `net10.0`, uses classic state-machine lowering even when the compiler itself runs on .NET 11.
- Pass `--no-runtime-async` to opt a direct compiler invocation out explicitly. For an SDK project, set `<UseRuntimeAsync>false</UseRuntimeAsync>`.
- Setting `<UseRuntimeAsync>true</UseRuntimeAsync>` or passing `--runtime-async` explicitly for an unsupported target is rejected instead of producing incompatible output.
- Raven-specific `Result<..., ...>` entry-point wrappers still use compiler-emitted bridge logic to map success and error payloads to process results.
- Custom task-like return types that rely on `AsyncMethodBuilderAttribute` are not supported yet.

## Synthesized string calls

String interpolation and string `+` calls normalize arguments through the ordinary
invocation conversion path after selecting `String.Concat`. The bound call preserves
boxing/reference conversions and parameter-array mapping, so portable emitters receive
arguments matching the selected signature. Overload selection and Runtime Contract
configuration are unchanged; ordinary .NET remains the default. This repairs missing
semantic information rather than adding a backend-specific conversion or metadata
encoding. Focused tests cover integer interpolation, value-only interpolation, string
addition, evaluation order and null text, with emitted .NET execution assertions.
