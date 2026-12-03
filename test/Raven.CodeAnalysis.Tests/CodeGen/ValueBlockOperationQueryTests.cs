using System.Reflection;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class ValueBlockOperationQueryTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void OperationQueriesPreserveValueStatementsInContextuallyTypedLambda(bool useAnalyzer)
    {
        const string source = """
            import System.*
            import System.Linq.*

            class Probe {
                static func Format(value: object) -> string {
                    if value is string[] items {
                        return string.Join(" & ", items.Select(item => {
                            let display = item
                            return if display.Length > 0 {
                                "(${display})"
                            } else {
                                display
                            }
                        }))
                    }
                    return "empty"
                }

                static func Run() -> string {
                    let items: string[] = ["A", "B"]
                    return Format(items)
                }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("ValueBlockQuery" + Guid.NewGuid().ToString("N"),
            [tree], TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var interpolation = tree.GetRoot().DescendantNodes().OfType<InterpolationSyntax>().Single();
        var local = model.GetSymbolInfo(interpolation.Expression).Symbol;

        if (useAnalyzer)
        {
            _ = new UnsafeUnwrapAnalyzer().Analyze(compilation).ToArray();
        }
        else
        {
            foreach (var method in tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>())
            {
                if (method.Body is null)
                    continue;
                var pending = new Stack<Operation>();
                pending.Push(Assert.IsAssignableFrom<Operation>(model.GetOperation(method.Body)));
                while (pending.TryPop(out var operation))
                {
                    foreach (var child in operation.ChildOperations)
                        pending.Push(child);
                }
            }
        }

        var reference = Assert.IsAssignableFrom<LocalReferenceOperation>(model.GetOperation(interpolation.Expression));
        Assert.Same(local, reference.Local);
        Assert.Equal("display", reference.Local.Name);
        Assert.Equal(SpecialType.System_String, reference.Type!.SpecialType);

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        Assert.Equal("(A) & (B)", assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
