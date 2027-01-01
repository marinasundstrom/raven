using System.Diagnostics;
using System.Text.Json;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

if (args.Length is < 2 or > 3)
{
    Console.Error.WriteLine("Expected the MSBuild input manifest, output assembly path and optional benchmark JSON path.");
    return 2;
}

using var process = Process.GetCurrentProcess();
var startCpu = process.TotalProcessorTime;
var startBytes = GC.GetTotalAllocatedBytes();
var clock = Stopwatch.StartNew();
using var manifest = JsonDocument.Parse(File.ReadAllBytes(args[0]));
var properties = manifest.RootElement.GetProperty("Properties");
var items = manifest.RootElement.GetProperty("Items");
var name = properties.GetProperty("AssemblyName").GetString()!;
var compiler = typeof(Compilation).Assembly;
var sources = Paths("Compile");
var references = Paths("ReferencePath");
#if BENCHMARK_SEED
const string expectedHost = "Raven.CodeAnalysis";
const string excludedLibrary = "Raven.CodeAnalysis.Raven.dll";
#else
const string expectedHost = "Raven.CodeAnalysis.Raven";
const string excludedLibrary = "Raven.CodeAnalysis.dll";
#endif
if (name != "Raven.CodeAnalysis.Raven" || compiler.GetName().Name != expectedHost || sources.Length == 0 ||
    File.Exists(Path.Combine(AppContext.BaseDirectory, excludedLibrary)) ||
    references.Any(path => Path.GetFileNameWithoutExtension(path) is "Raven.CodeAnalysis" or "Raven.CodeAnalysis.Raven"))
{
    Console.Error.WriteLine($"Expected Raven sources and an isolated {expectedHost} host with no compiler references.");
    return 1;
}

var symbols = properties.GetProperty("DefineConstants").GetString()!.Split(';', StringSplitOptions.RemoveEmptyEntries);
var parseOptions = new ParseOptions().WithPreprocessorSymbols(symbols);
Console.WriteLine($"Parsing {sources.Length} sources with {compiler.Location}");
var parseStart = clock.Elapsed;
var trees = sources.Select(path => SyntaxTree.ParseText(File.ReadAllText(path), parseOptions, path: path)).ToArray();
var parseEnd = clock.Elapsed;
var metrics = new PerformanceInstrumentation();
var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
    .WithFrameworkProjectionMode(FrameworkProjectionMode.None)
    .WithEmbedCoreTypes(true)
    .WithRuntimeAsync(false) // Exercise portable state machines after the .NET 11 runtime-async build.
    .WithPerformanceInstrumentation(metrics);
var compilation = Compilation.Create(name, trees, references.Select(MetadataReference.CreateFromFile).ToArray(), options);
var resources = items.GetProperty("EmbeddedResource").EnumerateArray().Select(item =>
{
    var path = item.GetProperty("FullPath").GetString()!;
    return new ResourceDescription(item.GetProperty("LogicalName").GetString()!, () => File.OpenRead(path), true);
});

Console.WriteLine($"Binding and emitting with {references.Length} references");
var interval = TimeSpan.FromMinutes(1);
using var progress = new Timer(_ =>
{
    var snapshot = metrics.DiagnosticBinding.CaptureSnapshot();
    Console.WriteLine($"{clock.Elapsed:g} completed {snapshot.FullPasses} full binding passes");
}, null, interval, interval);
using var image = new MemoryStream();
var emitStart = clock.Elapsed;
var result = compilation.Emit(image, null, new EmitOptions().WithManifestResources(resources));
var emitEnd = clock.Elapsed;
if (!result.Success)
{
    foreach (var error in result.Diagnostics.Where(d => d.Severity == DiagnosticSeverity.Error))
        Console.Error.WriteLine($"{error.Location.GetLineSpan()} {error}");
    return 1;
}

using var output = new FileStream(args[1], FileMode.CreateNew, FileAccess.Write);
image.WriteTo(output);
output.Flush();
clock.Stop();
Console.WriteLine($"{clock.Elapsed:g} emitted {output.Length} bytes");
if (args.Length == 3)
{
    process.Refresh();
    var measurement = new
    {
        host = expectedHost,
        sources = sources.Length,
        references = references.Length,
        elapsedSeconds = clock.Elapsed.TotalSeconds,
        parseSeconds = (parseEnd - parseStart).TotalSeconds,
        setupSeconds = (emitStart - parseEnd).TotalSeconds,
        bindAndEmitSeconds = (emitEnd - emitStart).TotalSeconds,
        writeSeconds = (clock.Elapsed - emitEnd).TotalSeconds,
        cpuSeconds = (process.TotalProcessorTime - startCpu).TotalSeconds,
        peakWorkingSetBytes = process.PeakWorkingSet64,
        allocatedBytes = GC.GetTotalAllocatedBytes() - startBytes,
        fullBindingPasses = metrics.DiagnosticBinding.CaptureSnapshot().FullPasses,
        outputBytes = output.Length
    };
    using var report = new FileStream(args[2], FileMode.CreateNew, FileAccess.Write);
    JsonSerializer.Serialize(report, measurement);
}
return 0;

string[] Paths(string key) => items.GetProperty(key).EnumerateArray()
    .Select(item => item.GetProperty("FullPath").GetString()!).ToArray();
