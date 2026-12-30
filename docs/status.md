# Release status and compatibility

Raven's shared compiler has explicit .NET and experimental neoCLR targets.
**.NET remains the primary and default target.** Existing samples and the SDK's
getting-started workflow continue to target .NET; neoCLR integration is opt-in.
Shared language features are unmarked; **.NET only** and **neoCLR only** call out
exclusive facilities or representations. Runtime/library availability and current
backend limitations are separate; see [target availability](compiler/target-platforms.md).

Raven is a working language and toolchain in preview. Releases include an SDK,
project templates, a VS Code extension, and compiler libraries. Syntax and
compiler APIs can still change between releases.

## Compiler bootstrap

The Raven compiler library can rebuild itself on .NET 11. The repository
includes both the C# bootstrap compiler and the Raven implementation on
`main`. We continue to test and maintain both. The SDK and language
server ship the stabilized C# implementation. The compiler runs on .NET
even when it produces native neoCLR assemblies.

Read the [bootstrap retrospective](https://github.com/marinasundstrom/raven/blob/main/docs/compiler/architecture/bootstrap-retrospective.md)
for the timeline, test results and lessons from the port.

## Install a release

Read the [0.1.17 release notes and migration guide](release-notes/0.1.17.md)
and download the [release assets](https://github.com/marinasundstrom/raven/releases/tag/v0.1.17).
Follow [Install and run Raven](getting-started.md) for the first-run path.

| Component | Current release |
| --- | --- |
| SDK host | Requires the .NET 11 SDK |
| Application targets | .NET 11 and .NET 10, with the matching targeting packs |
| Editor | VS Code extension distributed with the release |
| Libraries and projects | NuGet packages, MSBuild SDKs, and project templates |
| Browser projects | .NET 10 WebAssembly toolchain; requires `wasm-tools` |

See [Target platforms](compiler/target-platforms.md) for platform-specific requirements.
Supporting a target does not imply every .NET workload has the same level of validation.

## Release documentation and upcoming changes

The page footer identifies the documentation build and source revision. Match
examples to the compiler version you are using. The
[release notes](https://github.com/marinasundstrom/raven/releases) describe
published versions; the [changelog on main](https://github.com/marinasundstrom/raven/blob/main/CHANGELOG.md)
also includes unreleased work.

These pages target Raven **0.1.17**, including the SDK and browser playground.
The build footer marks this version as unreleased until its release tag exists.
Use the matching SDK when running the tour examples locally. Since 0.1.13,
`await operation?` and `try operation?` propagate after the complete `await` or
`try` expression. Use explicit operand parentheses to propagate inside it.

Raven 0.1.12 removed `try?`. Use `(try expression)?`, which composes exception
capture with ordinary propagation. Each postfix `?` propagates one carrier
layer. The older spelling remains accepted by the 0.1.11 compiler.

## Integer range refinements

**Experiment · neoCLR target**

```raven
public type Percentage = int is 0..=100
```

A method can accept and return `Percentage` across an assembly boundary. In the example below, Raven infers `Percentage` for `inferred`. The cast extracts the underlying integer.

```raven
let percentage: Percentage = 42
let inferred = Progress.Named(percentage)
let value = (int)inferred
```

Find the experiment branch and other ongoing work in the [repository README](https://github.com/marinasundstrom/raven/blob/main/README.md#experiments).

## Areas to evaluate separately

- **Component macros:** Blazor component and markup macros remain experimental.
  See the [component showcase](showcases/html-components.md) for scope and examples.
- **Embedded targets:** .NET nanoFramework has its own runtime and API surface.
  See [embedded IoT](workloads/embedded-iot.md) before choosing a board or workload.
- **C# interoperability:** Raven uses ordinary CLR types and metadata, but some
  source semantics intentionally differ. See [Raven for C# developers](raven-for-csharp-developers.md)
  and [nullability](lang/nullability.md).

Use the [roadmap](roadmap.md) for development priorities and
[GitHub issues](https://github.com/marinasundstrom/raven/issues) to report a
reproducible compiler or tooling problem.
