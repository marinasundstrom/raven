# Release status and compatibility

Raven 0.1.18 is a preview release. Install the .NET 11 SDK to run the tools.
You can build .NET 10 applications too if you install the matching targeting
packs. Syntax and compiler APIs can change between previews.

The SDK and examples target .NET by default. The experimental neoCLR target
has separate [runtime and library requirements](tools/target-platforms.md).

## Install a release

[Raven 0.1.18 on GitHub](https://github.com/marinasundstrom/raven/releases/tag/v0.1.18)
includes the release notes, installers, and VS Code extension.
Follow [Install and run Raven](getting-started.md) to create a console project.

| Component | Current release |
| --- | --- |
| SDK host | Requires the .NET 11 SDK |
| Application targets | .NET 11 and .NET 10, with the matching targeting packs |
| Editor | VS Code extension distributed with the release |
| Libraries and projects | NuGet packages, MSBuild SDKs, and project templates |
| Browser projects | .NET 10 WebAssembly toolchain; requires `wasm-tools` |

See [Target platforms](tools/target-platforms.md) for platform-specific requirements.
Supporting a target does not imply every .NET workload has the same level of validation.

## Matching documentation to a release

The page footer identifies the documentation build and source revision. Match
examples to the compiler version you are using. The
[release notes](https://github.com/marinasundstrom/raven/releases) describe
published versions. The [changelog on main](https://github.com/marinasundstrom/raven/blob/main/CHANGELOG.md)
also includes unreleased work.

These pages target Raven **0.1.18**, including the SDK and browser playground.
Use the matching SDK when running the tour examples locally. Since 0.1.13,
`await operation?` and `try operation?` propagate after the complete `await` or
`try` expression. Use explicit operand parentheses to propagate inside it.

Raven 0.1.12 removed `try?`. Use `(try expression)?`, which composes exception
capture with ordinary propagation. Each postfix `?` propagates one carrier
layer. The older spelling remains accepted by the 0.1.11 compiler.

## Areas to evaluate separately

- **Component macros:** Blazor component and markup macros remain experimental.
  See the [component showcase](showcases/html-components.md) for scope and examples.
- **Embedded targets:** .NET nanoFramework has its own runtime and API surface.
  See [embedded IoT](workloads/embedded-iot.md) before choosing a board or workload.
- **C# interoperability:** Raven uses ordinary CLR types and metadata, but some
  source semantics intentionally differ. See [Raven for C# developers](raven-for-csharp-developers.md)
  and [nullability](lang/nullability.md).

Use [GitHub issues](https://github.com/marinasundstrom/raven/issues) to report a
reproducible compiler or tooling problem.
