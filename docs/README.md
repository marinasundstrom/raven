# Documentation

RavenDoc publishes the guides selected in [ravendoc.json](ravendoc.json)
and its linked tables of contents. See [what belongs on the website](website.md#what-belongs-on-the-website)
when deciding where to add a page.

## User-facing documentation

Public documentation should help someone learn or use Raven. It should explain
what a feature does, when to use it, and show representative Raven examples.

### Learn Raven

* [Choose your learning path](learn.md)
* [Raven in 60 seconds](raven-in-60-seconds.md)
* [Install and run Raven](getting-started.md)
* [Introduction](introduction.md)
* [Raven for absolute beginners](raven-for-absolute-beginners.md)
* [Raven for C# developers](raven-for-csharp-developers.md)
* [Authoring Raven macros](macro-authoring.md)
* [Language docs](lang/README.md)
* [Domain modeling](lang/domain-modeling.md)

### Language reference

* [Find a feature](lang/reference/index.md)
* [Types and collections](lang/reference/type-system.md)
* [Functions and arguments](lang/reference/functions.md)

### Tools and libraries

* [Compiler and command line](tools/raven-compiler.md)
* [Target platforms](tools/target-platforms.md)
* [Projects](tools/project-system.md)
* [Extend a Raven project](compiler/extending-projects.md)
* [VS Code extension](tools/raven-vscode-extension.md)
* [Libraries and generated API references](libraries/index.md)

## Development documentation

* [Language specification](lang/spec/index.md) and [grammar](lang/spec/grammar.ebnf)
* [Compiler architecture](compiler/architecture/) and [compiler API notes](compiler/api/README.md)
* [Runtime contracts](compiler/runtime-contracts.md), [metadata import](compiler/metadata-import.md)
  and [nullable type projection](compiler/nullable-projection.md)
* [Target implementation notes](compiler/target-platforms.md) and
  [testing nanoFramework with a local compiler](compiler/nanoframework-local-build.md)
* [Distribution](compiler/distribution.md) and [roadmap](roadmap.md)

The [bootstrap retrospective](compiler/architecture/bootstrap-retrospective.md)
describes the port of the compiler library to Raven. See the
[bootstrap procedure](compiler/architecture/bootstrap-procedure.md) to
rebuild it on .NET 11 and compare the results with the C# compiler.

Other contributor material lives in these directories.

* `docs/compiler/architecture/`
* `docs/compiler/design/`
* `docs/compiler/development/`
* `docs/design/`
* `docs/investigations/`
* `docs/lang/proposals/`
* `docs/testing/`

The [Playground architecture](design/playground.md) document describes the
browser editor, compiler worker, sample-link contract, security boundaries,
and build and test workflow.

The [macro source shapes inventory](compiler/development/macro-shapes.md)
categorizes existing macro carriers and future syntax candidates.

Do not link to these areas from published pages. When a proposal becomes part
of the language, move its user-relevant behavior into the specification and
learning material rather than publishing the proposal as the feature guide.
