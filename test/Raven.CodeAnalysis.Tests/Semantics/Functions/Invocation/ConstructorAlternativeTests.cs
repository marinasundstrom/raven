using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class ConstructorAlternativeTests : CompilationTestBase
{
    [Theory]
    [InlineData("handler: func (id: int) => id, label: \"test\"", 0)]
    [InlineData("HANDLER: func (id: int) => id, LABEL: \"test\"", 0)]
    [InlineData("handler: func (id: string) => id.Length, label: \"test\"", 1)]
    public void NamedCallback_SelectsByParameterName(string arguments, int arity)
    {
        var type = SelectedType($$"""
            class Apply {
                init(label: string, handler: int -> int) {}
            }
            class Apply<T> {
                init(label: string, handler: T -> int) {}
            }
            let run = Apply({{arguments}})
            """);
        Assert.Equal(arity, type.Arity);
        if (arity == 1)
            Assert.Equal(SpecialType.System_String, Assert.Single(type.TypeArguments).SpecialType);
    }

    [Theory]
    [InlineData("func (x: int) => x", 0)]
    [InlineData("func (x: int) => x, func (y: int) => y", 0)]
    [InlineData("func (x: string) => x.Length, func (y: string) => y.Length", 1)]
    public void ExpandedCallbacks_ProbeDelegateElementType(string arguments, int arity)
    {
        var type = SelectedType($$"""
            import System.*
            class Apply {
                init(params handlers: Func<int, int>[]) {}
            }
            class Apply<T> {
                init(params handlers: Func<T, int>[]) {}
            }
            let run = Apply({{arguments}})
            """);
        Assert.Equal(arity, type.Arity);
        if (arity == 1)
            Assert.Equal(SpecialType.System_String, Assert.Single(type.TypeArguments).SpecialType);
    }

    private NamedTypeSymbol SelectedType(string source)
    {
        var (compilation, tree) = CreateCompilation(source);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.Empty(errors);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var creation = Assert.IsType<BoundObjectCreationExpression>(compilation.GetSemanticModel(tree).GetBoundNode(call));
        return Assert.IsAssignableFrom<NamedTypeSymbol>(creation.Type);
    }
}
