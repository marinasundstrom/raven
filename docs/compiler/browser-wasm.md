# Browser WebAssembly applications

Raven can build framework-free browser applications on the .NET WebAssembly
runtime. This application type uses `Microsoft.NET.Sdk.WebAssembly`; it does
not reference Blazor or ASP.NET Core.

Create an application with either scaffold channel:

```bash
rvn init browser --name RavenBrowser

# Or, after installing Raven.Templates:
dotnet new raven-browser --name RavenBrowser
```

Install the standard .NET WebAssembly build tools once, then run the project:

```bash
dotnet workload install wasm-tools
dotnet run --project RavenBrowser/RavenBrowser.rvnproj
```

The generated project composes the Raven compiler SDK with the .NET browser
toolchain:

```xml
<Project Sdk="Raven.Sdk/VERSION;Microsoft.NET.Sdk.WebAssembly">
  <PropertyGroup>
    <TargetFramework>net10.0</TargetFramework>
    <AssemblyName>RavenBrowser</AssemblyName>
    <OutputType>Exe</OutputType>
    <AllowUnsafeBlocks>true</AllowUnsafeBlocks>
  </PropertyGroup>
</Project>
```

`wwwroot/main.js` imports the generated `_framework/dotnet.js` module and
creates the runtime, registers the `raven` import module, and starts the managed
entry point with `runMain()`. The WebAssembly SDK copies the static files and
managed runtime into the browser application bundle.
`dotnet run` serves that bundle locally; `dotnet publish -c Release` produces
the optimized static deployment output.

## JavaScript interoperability

The initial application demonstrates both directions across the boundary in
the two forms supported by .NET's browser runtime. Raven calls a typed
JavaScript method and supplies a Raven lambda as a managed delegate. It also
exports a named Raven method that JavaScript discovers through the application
assembly's export object:

```raven
import System.Runtime.InteropServices.JavaScript.*

partial class BrowserInterop {
    [JSImport("setGreeting", "raven")]
    static partial func SetGreeting(
        message: string,
        [JSMarshalAs<JSType.Function<JSType.String>>] onRendered: Action<string>
    );

    [JSExport]
    static func FormatGreeting(name: string) -> string
        => "JavaScript invoked Raven: Hello, $name!"
}

func Main() {
    match JSHost.GlobalThis.GetPropertyAsJSObject("ravenCallback") {
        null => Console.Error.WriteLine("JavaScript did not provide the callback element.")
        JSObject callbackElement => {
            use callback = callbackElement
            let href = JSHost.GlobalThis.GetPropertyAsString("ravenLocation")

            BrowserInterop.SetGreeting(
                "Hello from Raven WebAssembly at $href",
                message => callback.SetProperty("textContent", message)
            )
        }
    }
}
```

`wwwroot/main.js` registers the imported method and resolves the named Raven
export before running the managed entry point:

```javascript
setModuleImports('raven', {
    setGreeting(message, onRendered) {
        document.querySelector('#app').textContent = message;
        onRendered('JavaScript called back into Raven.');
    }
});

const config = getConfig();
const exports = await getAssemblyExports(config.mainAssemblyName);
document.querySelector('#export').textContent =
    exports.BrowserInterop.FormatGreeting('from the browser');
```

Raven's built-in JavaScript interop source generator recognizes the same
`[JSImport]` and `[JSExport]` declaration shapes used by C#. It supplies import
partial method bodies and export registration/marshalling wrappers before
binding and emit. The first supported marshalling slice is deliberately small:
imports are static partial methods returning `unit`, with `string` and
`Action<string>` parameters; exports are static methods with bodies returning
`string` and accepting `string` parameters. Unsupported imports report
`RVNJS001`, and unsupported exports report `RVNJS002`.
`JSHost` and `JSObject` remain available for direct property-oriented interop.

See the runnable [`browser-wasm` sample](https://github.com/marinasundstrom/raven/tree/main/samples/projects/browser-wasm)
and Microsoft's
[JavaScript `[JSImport]`/`[JSExport]` interop with a WebAssembly Browser App](https://learn.microsoft.com/aspnet/core/client-side/dotnet-interop/wasm-browser-app?view=aspnetcore-10.0)
documentation for the underlying runtime model.
