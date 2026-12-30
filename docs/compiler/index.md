# Raven tools

Use `rvn run hello.rvn` to run a file and `rvn build` to build a project.
The SDK includes `rvnc`, the compiler driver, and references the
[Raven Core Library](../tools/raven-core-library.md) by default. If you need the
SDK, start with [Install and run Raven](../getting-started.md).

- [Compiler and command-line tools](../tools/raven-compiler.md)
- [Target platforms](../tools/target-platforms.md)
- [Project system](../tools/project-system.md)
- [Extend a project](extending-projects.md)
- [VS Code extension](../tools/raven-vscode-extension.md)
- [Diagnostics](diagnostics.md)
- [Built-in analyzers](analyzers/built-in.md)
- [Analyzer configuration](analyzers/configuration.md)
- [JSON serialization](json-serialization.md)

## Extend Raven

Use [source generators](source-generators.md) to add code during a build.
See [project extensions](extending-projects.md) to choose between generators,
macros, and analyzers.
