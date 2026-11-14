using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class OverloadSelectionOrderTests : CompilationTestBase
{
    [Theory]
    [InlineData(0, 1, 2)]
    [InlineData(0, 2, 1)]
    [InlineData(1, 0, 2)]
    [InlineData(1, 2, 0)]
    [InlineData(2, 0, 1)]
    [InlineData(2, 1, 0)]
    public void CrossedParameterPreferencesRemainAmbiguous(int first, int second, int third)
    {
        var overloads = new[]
        {
            "static func Pick(x: Base1, y: Derived2) -> int => 1",
            "static func Pick(x: Derived1, y: Base2) -> int => 2",
            "static func Pick(x: Mid1, y: Derived2) -> int => 3"
        };
        var source = $$"""
            open class Base1 {}
            open class Mid1 : Base1 {}
            class Derived1 : Mid1 {}
            open class Base2 {}
            class Derived2 : Base2 {}
            class C {
                {{overloads[first]}}
                {{overloads[second]}}
                {{overloads[third]}}
                static func Run() -> int => Pick(Derived1(), Derived2())
            }
            """;
        var (compilation, tree) = CreateCompilation(source, options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Single(node => node.Expression.ToString() == "Pick");
        var info = compilation.GetSemanticModel(tree).GetSymbolInfo(call);
        Assert.Null(info.Symbol);
        Assert.Equal(CandidateReason.Ambiguous, info.CandidateReason);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.CallIsAmbiguous);
    }
}
