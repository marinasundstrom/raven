# Raven libraries

Choose a library by where your code runs. Use `Raven.Core` in an application,
`Raven.Macros` for compile-time transformations, and `Raven.CodeAnalysis` in
a tool that reads or analyzes Raven source.

## Core extensions

`Raven.Core` provides `Optional`, `Result`, error helpers, parsing projections,
sequence extensions, unions, and JSON integration.

- [Learn how Raven.Core fits into the language](../compiler/raven-core-library.md)
- [Browse the Core extensions API reference](raven-core/)

## Macros

`Raven.Macros` provides the standard compile-time macros, including `quote!`,
`compile!`, `query!`, and the `Error` macros. Import `Raven.Macros.*` to bring
their short aliases into scope.

- [Learn how Raven.Macros is referenced and authored](../compiler/raven-macros-library.md)
- [Browse the Macros API reference](raven-macros/)

## Compiler APIs

`Raven.CodeAnalysis` provides syntax trees, compilations, semantic models,
symbols, diagnostics and workspace APIs for tools built around Raven.

- [Read the compiler documentation](../compiler/index.md)
- [Browse the Compiler APIs reference](raven-codeanalysis/)
