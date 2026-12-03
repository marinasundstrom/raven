using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class NestedTypeBinderRecoveryTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RecoveredNestedTypeBinderPreservesOverrideDispatch(bool repeatRecovery)
    {
        var tree = SyntaxTree.ParseText("""
            open class Visitor {
                virtual func Read() -> int => 1
            }

            static class Probe {
                private class Collector : Visitor {
                    override func Read() -> int => 3
                }

                static func Run() -> int {
                    let visitor: Visitor = Collector()
                    return visitor.Read()
                }
            }
            """);
        var compilation = Compilation.Create("NestedBinder" + Guid.NewGuid().ToString("N"),
            [tree], TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>()
            .Single(node => node.Identifier.ValueText == "Collector");
        var symbol = model.GetDeclaredSymbol(declaration);

        for (var i = 0; i < (repeatRecovery ? 2 : 1); i++)
        {
            var binder = model.GetBinder(declaration);
            // Incremental operation queries can cache this scope with declaration completion suppressed.
            using (compilation.SuppressSourceNamespaceLookupDeclarationCompletion())
                model.CacheBinderForNode(declaration, binder);

            Assert.Same(symbol, model.GetBinder(declaration).ContainingSymbol);
        }

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        Assert.Equal(3, assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
