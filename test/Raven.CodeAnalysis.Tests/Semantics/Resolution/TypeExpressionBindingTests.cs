using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class TypeExpressionBindingTests
{
    [Theory]
    [InlineData("Box<Outer.Secret>()", "RAV0500")]
    [InlineData("Box<Outer.Hidden<int>>()", "RAV0500")]
    [InlineData("Box<Outer.Secret>.Number", "RAV0500")]
    [InlineData("Box<Outer.Hidden<int>>.Number", "RAV0500")]
    [InlineData("Box<Outer.Secret[]>.Number", "RAV0500")]
    [InlineData("Box<System.Missing>.Number", "RAV0234")]
    [InlineData("Box<System.Missing<int>>()", "RAV0234")]
    [InlineData("Box<Outer.Missing>.Number", "RAV0117")]
    public void InvalidQualifiedArgumentReportsOneErrorAtTheName(string expression, string expected)
    {
        var (compilation, tree) = Create(expression);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(expected, diagnostic.Id);
        var name = tree.GetRoot().DescendantNodes().OfType<QualifiedNameSyntax>().Last().Right;
        Assert.Equal(name.Span, diagnostic.Location.SourceSpan);
    }

    [Theory]
    [InlineData("Box<Outer.Visible<int>>.Number")]
    [InlineData("Box<(int)>.Number")]
    [InlineData("Box<(int, string)>.Number")]
    [InlineData("Box<System.Collections.Generic.Dictionary<int, string>>.Number")]
    [InlineData("Outer.Read()")]
    public void ValidTypeArgumentsPreserveStaticMemberType(string expression)
    {
        var (compilation, tree) = Create(expression);
        var initializer = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().Initializer!.Value;
        var model = compilation.GetSemanticModel(tree);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(initializer).Type?.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    private static (Compilation, SyntaxTree) Create(string expression)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Box<T> {
                static val Number: int => 42
            }

            class Outer {
                private class Secret {}
                private class Hidden<T> {}
                class Visible<T> {}

                static func Read() -> int => Box<Outer.Secret>.Number
            }

            class Probe {
                static func Run() -> unit {
                    let result = {{expression}}
                }
            }
            """);
        var compilation = Compilation.Create("QualifiedArgument", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        return (compilation, tree);
    }
}
