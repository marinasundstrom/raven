# Build applications with Raven

Start with a [single file](file-based-apps.md) for a script or a
[web API](web-api.md) for a service. If you already have a project,
choose a deployment guide for your container or device.

## Available guides

### [Containerize an application](containerization.md)

Publish a Raven project as an OCI container image with the .NET SDK, without a
Dockerfile. Load it into Docker or Podman, save it as an archive, or push it
directly to a registry.

### [Web APIs with ASP.NET Core](web-api.md)

Build a Minimal API with routes, OpenAPI, async handlers, streaming responses,
records, and unions. The guide keeps application composition in `Program.rvn`
and places domain models and handler functions in `Domain.rvn`.

### [File-based applications](file-based-apps.md)

Execute a single Raven source file without a project or separate build step,
pass arguments, use a Unix shebang, and learn when to move into a `.rvnproj`.

### [IoT monitoring and Native AOT](iot-monitor.md)

Poll an asynchronous telemetry stream, model device states and errors, split a
device boundary into its own file, and publish a native executable for an edge
device.

### [Embedded IoT with .NET nanoFramework](embedded-iot.md)

Read a temperature sensor on a microcontroller, model unavailable and alarm
states, drive GPIO output, and package Raven code as a nanoFramework image.

<a id="workload-guide-principles"></a>

## Choosing a project

A single file works well for a command you run locally. Move to a
[project](../compiler/project-system.md) when you need multiple source
files or package references. For a device, check whether you can run a
.NET executable or need a nanoFramework image before choosing a sample.

For individual language concepts, use the [language feature guides](../lang/features/index.md).
For compiler and project commands, use the [tooling documentation](../compiler/index.md).
