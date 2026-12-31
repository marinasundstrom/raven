# Target platforms

Start with .NET for the SDK templates and examples. Install the .NET 11 SDK
to run Raven. To build for .NET 10, install the matching targeting packs
and set `TargetFramework` to `net10.0` in your [project](project-system.md).

| I want to build | Where to start |
| --- | --- |
| A console program | [Install and run Raven](../getting-started.md) |
| An ASP.NET Core service | [Web API](../workloads/web-api.md) |
| A container image | [Containerization](../workloads/containerization.md) |
| A browser app | [Browser WebAssembly](../compiler/browser-wasm.md) with the .NET 10 `wasm-tools` workload |
| An app for a microcontroller | [.NET nanoFramework](../compiler/nanoframework.md) with compatible board firmware |

## Reading target availability

[Compare language features on .NET and neoCLR](../lang/reference/target-support.md)
to see which parts of your code you can share.

Unmarked examples use shared language features. **.NET only** and
**neoCLR only** indicate where a particular feature or runtime behavior
is available. A shared language feature can still depend on a library
that your device or runtime lacks.

## Native neoCLR

The experimental neoCLR target requires a matching neoCLR runtime and
libraries. Check [neoCLR language features](../lang/reference/neoclr-features.md)
for how modules, `Self`, and intersection types affect portable code.
The [release status](../status.md) lists the requirements for the published SDK.
