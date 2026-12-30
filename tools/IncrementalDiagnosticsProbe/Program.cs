using System.Collections.Immutable;
using System.Diagnostics;
using System.Globalization;

#if ROSLYN
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;
#else
using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Text;
#endif

if (args is not [var referenceDirectory, var scenario, var size, var roundsArg, var editsArg])
    throw new ArgumentException("Expected a reference directory, scenario, file count, rounds and edits per round.");

var files = int.Parse(size, CultureInfo.InvariantCulture);
var verify = roundsArg == "verify";
var rounds = verify ? 1 : int.Parse(roundsArg, CultureInfo.InvariantCulture);
var edits = int.Parse(editsArg, CultureInfo.InvariantCulture);
if (files < 2 || rounds < 1 || edits < 2 || edits % 2 != 0)
    throw new ArgumentException("Use at least two files, one round and a positive even edit count.");

var references = Directory.GetFiles(referenceDirectory, "*.dll")
    .Order(StringComparer.Ordinal).Select(path => MetadataReference.CreateFromFile(path)).ToArray();
if (references.Length == 0)
    throw new ArgumentException("No reference assemblies found.");

#if ROSLYN
var compiler = typeof(CSharpCompilation).Assembly;
const string extension = "cs";
const string missingOperand = "CS1525";
const string missingName = "CS0103";
const string missingMember = "CS0117";
using var workspace = new AdhocWorkspace();
var project = workspace.AddProject("App", LanguageNames.CSharp)
    .WithCompilationOptions(new CSharpCompilationOptions(OutputKind.DynamicallyLinkedLibrary))
    .WithMetadataReferences(references);
#else
var compiler = typeof(Compilation).Assembly;
const string extension = "rvn";
const string missingOperand = "RAV1000";
const string missingName = "RAV0103";
const string missingMember = "RAV0117";
var metrics = new PerformanceInstrumentation();
var workspace = new AdhocWorkspace();
var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithPerformanceInstrumentation(metrics);
var project = workspace.CurrentSolution.AddProject("App", compilationOptions: options)
    .Projects.Single().WithMetadataReferences(references);
#endif

Console.Error.WriteLine($"{compiler.Location} ({compiler.GetName().Version}), {references.Length} references");
var (original, replacement, error) = scenario switch
{
    "cached" => ("", "", ""),
    "syntax" => ("units * 2", "units * ", missingOperand),
    "trivia" => ("units * 2", "units  * 2", ""),
    "body" => ("units * 2", "units * 3", ""),
    "error" => ("units * 2", "missing * 2", missingName),
    "api" => ("Total", "Subtotal", missingMember),
    _ => throw new ArgumentException($"Unknown scenario {scenario}")
};

for (var i = 2; i < files; i++)
    project = project.AddDocument($"C{i}.{extension}", SourceText.From($"class C{i} {{}}")).Project;

string Read(string name) => File.ReadAllText(Path.Combine(AppContext.BaseDirectory, "Samples", $"{name}.{extension}"));
var source = Read("Pricing");
var offset = source.IndexOf(original, StringComparison.Ordinal);
if (scenario != "cached" && (offset < 0 || offset != source.LastIndexOf(original, StringComparison.Ordinal)))
    throw new InvalidOperationException("The edit must have exactly one target.");

var text = SourceText.From(source);
var pricing = project.AddDocument($"Pricing.{extension}", text);
var invoice = pricing.Project.AddDocument($"Invoice.{extension}", SourceText.From(Read("Invoice")));
if (!workspace.TryApplyChanges(invoice.Project.Solution))
    throw new InvalidOperationException("Failed to open project.");

var query = scenario == "api" ? invoice.Id : pricing.Id;
ImmutableArray<Diagnostic> Query()
{
    if (scenario == "syntax")
    {
#if ROSLYN
        var tree = workspace.CurrentSolution.GetDocument(query).GetSyntaxTreeAsync().GetAwaiter().GetResult();
        return tree.GetDiagnostics().ToImmutableArray();
#else
        return workspace.GetDocumentSyntaxDiagnostics(project.Id, query);
#endif
    }

#if ROSLYN
    var model = workspace.CurrentSolution.GetDocument(query).GetSemanticModelAsync().GetAwaiter().GetResult();
    return model.GetDiagnostics();
#else
    return workspace.GetDocumentDiagnostics(project.Id, query);
#endif
}

void Check(string expected, int amount)
{
    var diagnostics = Query();
    if (expected.Length == 0 ? !diagnostics.IsEmpty :
        diagnostics.Length != 1 || diagnostics[0].Id != expected || diagnostics[0].Severity != DiagnosticSeverity.Error)
        throw new InvalidOperationException($"Expected '{expected}', got [{string.Join(", ", diagnostics)}]");

    if (verify)
    {
        Verification.Compare(workspace, project.Id, diagnostics, references, files,
            text.ToString(), Read("Invoice"), query == invoice.Id, expected, amount);
    }
}

void Replay(int count)
{
    for (var i = 0; i < count; i++)
    {
        var apply = i % 2 == 0;
        if (scenario != "cached")
        {
            var span = new TextSpan(offset, apply ? original.Length : replacement.Length);
            text = text.Replace(span, apply ? replacement : original);
            if (!workspace.TryApplyChanges(workspace.CurrentSolution.WithDocumentText(pricing.Id, text)))
                throw new InvalidOperationException("Failed to apply edit.");
        }
        Check(apply ? error : "", apply && scenario == "body" ? 15 : 10);
    }
}

Check("", 10);
if (verify)
{
    Replay(2);
    return;
}

using var process = Process.GetCurrentProcess();
Replay(6);
Console.WriteLine("round,operations,wallUs,cpuUs,allocatedBytes,gen0,gen1,gen2,liveBefore,liveAfter,rssBefore,rssAfter,incrementalPasses,fullPasses");
var count = scenario == "cached" ? 500 : edits;
var live = GC.GetTotalMemory(forceFullCollection: true);
for (var round = 1; round <= rounds; round++)
{
    process.Refresh();
    var rss = process.WorkingSet64;
#if !ROSLYN
    var before = metrics.DiagnosticBinding.CaptureSnapshot();
#endif
    var gen0 = GC.CollectionCount(0);
    var gen1 = GC.CollectionCount(1);
    var gen2 = GC.CollectionCount(2);
    // Roslyn can move work to other threads. Measure a single implementation per process.
    var cpu = process.TotalProcessorTime;
    var allocated = GC.GetTotalAllocatedBytes(precise: true);
    var start = Stopwatch.GetTimestamp();
    Replay(count);
    var time = Stopwatch.GetElapsedTime(start);
    var bytes = GC.GetTotalAllocatedBytes(precise: true) - allocated;
    var used = process.TotalProcessorTime - cpu;
    gen0 = GC.CollectionCount(0) - gen0;
    gen1 = GC.CollectionCount(1) - gen1;
    gen2 = GC.CollectionCount(2) - gen2;
#if ROSLYN
    const string passes = ",";
#else
    var delta = DiagnosticBindingInstrumentation.Subtract(metrics.DiagnosticBinding.CaptureSnapshot(), before);
    var passes = $"{delta.IncrementalPasses},{delta.FullPasses}";
#endif
    var retained = GC.GetTotalMemory(forceFullCollection: true);
    process.Refresh();
    Console.WriteLine(FormattableString.Invariant(
        $"{round},{count},{time.TotalMicroseconds / count:F3},{used.TotalMicroseconds / count:F3},{(double)bytes / count:F2},{gen0},{gen1},{gen2},{live},{retained},{rss},{process.WorkingSet64},{passes}"));
    live = retained;
}
GC.KeepAlive(workspace);
