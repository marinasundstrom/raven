using System.Collections.Immutable;
using System.Runtime.Loader;
using System.Text.Json;

#if ROSLYN
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
#else
using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
#endif

internal static class Verification
{
    internal static void Compare(AdhocWorkspace workspace, ProjectId id, ImmutableArray<Diagnostic> observed,
        MetadataReference[] references, int files, string pricing, string invoice, bool checkCaller, string expected, int amount)
    {
        // Recreate every tree from plain text. No references to the previous syntax or semantic state.
        var sources = Enumerable.Range(2, files - 2).Select(i => $"class C{i} {{}}").Append(pricing).Append(invoice);
#if ROSLYN
        var incremental = workspace.CurrentSolution.GetProject(id).GetCompilationAsync().GetAwaiter().GetResult();
        var fresh = CSharpCompilation.Create("App", sources.Select(s => CSharpSyntaxTree.ParseText(s)), references,
            new CSharpCompilationOptions(OutputKind.DynamicallyLinkedLibrary));
#else
        var incremental = workspace.GetCompilation(id);
        var fresh = Compilation.Create("App", sources.Select(s => SyntaxTree.ParseText(s)).ToArray(), references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
#endif
        var expectedSource = checkCaller ? invoice : pricing;
        string[] Describe(IEnumerable<Diagnostic> diagnostics)
        {
            return diagnostics.Select(d =>
            {
                if (d.Location.SourceTree?.GetText().ToString() != expectedSource)
                    throw new InvalidOperationException($"Diagnostic on unexpected source snapshot: {d}");
                var span = d.Location.SourceSpan;
                return $"{d.Id} {d.Severity} {span.Start}+{span.Length} {d.GetMessage()}";
            }).Order(StringComparer.Ordinal).ToArray();
        }

        var baseline = Describe(fresh.GetDiagnostics());
        foreach (var actual in new[] { Describe(observed), Describe(incremental.GetDiagnostics()) })
        {
            if (!actual.SequenceEqual(baseline))
                throw new InvalidOperationException($"Fresh [{string.Join(", ", baseline)}], observed [{string.Join(", ", actual)}]");
        }

        foreach (var compilation in new[] { incremental, fresh })
        {
            using var image = new MemoryStream();
            var result = compilation.Emit(image);
            if (expected.Length == 0)
            {
                if (!result.Success)
                    throw new InvalidOperationException($"Emit failed: {string.Join(", ", result.Diagnostics)}");
                if (Execute(image) != amount)
                    throw new InvalidOperationException($"Expected Invoice.Amount(5) to return {amount}.");
            }
            else if (result.Success || !result.Diagnostics.Any(d => d.Id == expected && d.Severity == DiagnosticSeverity.Error))
            {
                throw new InvalidOperationException($"Expected emission to reject the input with {expected}.");
            }
        }

        Console.WriteLine(JsonSerializer.Serialize(new { diagnostics = baseline, value = expected.Length == 0 ? (int?)amount : null }));
    }

    private static int Execute(MemoryStream image)
    {
        var context = new AssemblyLoadContext(null, isCollectible: true);
        try
        {
            image.Position = 0;
            var type = context.LoadFromStream(image).GetType("Invoice", throwOnError: true);
            return (int)type.GetMethod("Amount").Invoke(Activator.CreateInstance(type), [5]);
        }
        finally
        {
            context.Unload();
        }
    }
}
