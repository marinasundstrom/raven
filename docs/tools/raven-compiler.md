# Compiler and command line

Use `rvn` for everyday work. In a folder containing `hello.rvn`, run

```sh
rvn run hello.rvn
```

Pass arguments to your program after `--`, for example `rvn run hello.rvn -- Ada`.
See [file-based applications](../workloads/file-based-apps.md) for adding dependencies.

## Work with a project

Run these commands from the folder containing your [project](project-system.md).

| Command | When to use it |
| --- | --- |
| `rvn build` | Check that the project compiles without starting the app |
| `rvn run` | Build and start the app |
| `rvn clean` | Remove build outputs |
| `rvn doctor` | Check your Raven installation |
| `rvn --version` | Check which release is active |

If the folder contains several projects, pass a project name, for example
`rvn run HelloRaven.rvnproj`.

## Compile a file directly

Use `rvnc` when a script needs the compiled assembly. The following
command writes `hello.dll` without launching the program.

```sh
rvnc hello.rvn -o hello.dll
```

If compilation fails, look up the reported code in [diagnostics](../compiler/diagnostics.md).
