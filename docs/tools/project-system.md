# Create and build a project

Start in an empty directory. Create a console project and run it.

```sh
rvn init --type console --name HelloRaven
rvn run HelloRaven.rvnproj
```

Use `rvn init --list` to see the other installed templates.

## Choose a framework

Open the generated `.rvnproj` file. Keep its SDK version and edit the
properties inside `PropertyGroup`. For example, these settings build
a console application for .NET 11.

```xml
<PropertyGroup>
  <TargetFramework>net11.0</TargetFramework>
  <OutputType>Exe</OutputType>
</PropertyGroup>
```

Use `Library` for a reusable library. Check [target platforms](target-platforms.md)
before changing frameworks.

## Add a dependency

To use another project, add an item group inside `Project` and adjust
the path relative to your `.rvnproj` file.

```xml
<ItemGroup>
  <ProjectReference Include="../Shared/Shared.rvnproj" />
</ItemGroup>
```

For a NuGet package, use `PackageReference` with the package name and
version. See [.NET interoperability](../lang/features/dotnet-interop.md)
and [project extensions](../compiler/extending-projects.md).

## Build vs publish outputs

Run `rvn build` to compile for local use. Look under `bin` for the
active configuration. To prepare files for deployment, run

```sh
dotnet publish HelloRaven.rvnproj -c Release
```

Use the publish folder printed by the command. Copy the whole folder
so the application can find its dependencies.

For neoCLR applications and tools that open workspace manifests, see the [TOML project format](toml-projects.md).
