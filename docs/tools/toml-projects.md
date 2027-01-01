# The raven.toml project format

A Raven project can describe its sources, output and dependencies in a TOML file. Place `raven.toml` beside your sources. This example builds a neoCLR executable named Shipping and requests the Preview 25 version of Neo.Web.

```toml
[project]
name = "Shipping"
version = "0.1.0"
type = "executable"
target = "neoclr"

[dependencies]
"Neo.Web" = "0.1.0-preview.25"

[build]
optimize = true
```

## Project identity and target

| Field in `[project]` | Meaning |
| --- | --- |
| `name` | Required. Names the project and its output assembly, such as `Shipping.dll`. |
| `version` | Optional package version for this project. |
| `type` | `"executable"` (default) or `"library"`. |
| `target` | `"dotnet"` (default) or `"neoclr"`. |
| `framework` | .NET only. Selects a target framework such as `"net10.0"`. |

## Dependencies

Each entry in `[dependencies]` maps a package ID to a version string. Quote dotted IDs such as `"Neo.Web"` so TOML treats the whole name as one key. For neoCLR, the resolver checks the requested ID and exact version against the installed SDK catalog. Both TOML and MSBuild projects use this resolver.

## Build inputs and options

By default Raven discovers source files recursively below the manifest, skipping hidden directories and build outputs such as `bin` and `obj`. For a project with shared sources, local libraries or prebuilt assemblies, select the inputs explicitly. Paths are relative to the manifest.

```toml
[build]
sources = ["Main.rvn", "../shared/Shipment.rvn", "handlers/*.rvn"]
project-references = ["../ParcelTools/raven.toml"]
references = ["lib/External.dll"]
optimize = true
```

- `sources` replaces implicit discovery. Wildcards in the filename match files directly inside the named directory.
- `project-references` lists local project files. Use this for a source library or a host compiler plugin. The referenced project can use TOML or MSBuild.
- `references` lists existing assembly files compatible with the project's target.
- `optimize` enables release optimizations. It defaults to `false`.

## Open or build a project

Tools can pass the manifest path to `RavenWorkspace.OpenProject("raven.toml")`. The workspace reads TOML directly and evaluates a `.rvnproj` through MSBuild. Use a `.rvnproj` for MSBuild imports, conditions or custom targets. For the standard .NET SDK workflow, see [Create and build a project](project-system.md).

With the development neoCLR SDK, run `neo build` or `neo run` from the directory containing the manifest. The [neoCLR project guide](https://marinasundstrom.github.io/neoCLR/raven/toml-projects.html) includes Shipping's source, expected output and project selection rules.
