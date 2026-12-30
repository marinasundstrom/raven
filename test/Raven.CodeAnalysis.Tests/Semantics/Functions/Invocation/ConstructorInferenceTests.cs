using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class ConstructorInferenceTests : CompilationTestBase
{
    [Theory]
    [InlineData("Value")]
    [InlineData("value")]
    public void NamedArgumentUsesTheSameLabelMatchingAsOverloadResolution(string label)
    {
        var (compilation, tree) = CreateCompilation($$"""
            class Box<T> {
                init(Value: T) {}
            }
            let box = Box({{label}}: 42)
            """);
        var type = ConstructedType(compilation, tree);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(type.TypeArguments).SpecialType);
    }

    [Theory]
    [InlineData("T")]
    [InlineData("U")]
    public void ParameterlessCallCanUseATargetOwnedByTheEnclosingMethod(string parameter)
    {
        var (compilation, tree) = CreateCompilation($$"""
            class Box<T> {}
            class Factory {
                static func Make<{{parameter}}>() -> Box<{{parameter}}> {
                    let result: Box<{{parameter}}> = Box()
                    return result
                }
            }
            """);
        var type = ConstructedType(compilation, tree);
        var argument = Assert.IsAssignableFrom<TypeParameterSymbol>(Assert.Single(type.TypeArguments));
        Assert.Equal(TypeParameterOwnerKind.Method, argument.OwnerKind);
        Assert.Equal(parameter, argument.Name);
    }

    private sealed class Context : ConstructorAccessibility
    {
        public bool IsConstructorAccessible(MethodSymbol constructor) => true;
    }

    [Fact]
    public void VectorConstructorRejectsMatrixBeforeOverloadResolution()
    {
        var (compilation, _) = CreateCompilation("""
            class Box<T> {
                init(items: T[]) {}
            }
            class Inputs {
                static func Supply(vector: int[], matrix: int[,]) {}
            }
            """);
        Assert.Empty(compilation.GetDiagnostics());
        var box = compilation.GetTypeByMetadataName("Box`1")!;
        var inputs = compilation.GetTypeByMetadataName("Inputs")!;
        var supply = Assert.IsAssignableFrom<MethodSymbol>(Assert.Single(inputs.GetMembers("Supply")));

        NamedTypeSymbol? Infer(int index) => ConstructorInference.FromArguments(new Context(), box,
            [new BoundArgument(new BoundParameterAccess(supply.Parameters[index]), RefKind.None, null)]);

        Assert.Null(Infer(1));
        var vector = Assert.IsAssignableFrom<NamedTypeSymbol>(Infer(0));
        Assert.Equal(SpecialType.System_Int32, Assert.Single(vector.TypeArguments).SpecialType);
    }

    [Fact]
    public void VectorOverloadCannotInferItsElementFromAMatrix()
    {
        var (compilation, tree) = CreateCompilation("""
            class Box<T> {
                init(items: T[]) {}
                init(item: T) {}
            }
            func Wrap(matrix: int[,]) {
                let box = Box(matrix)
            }
            """);
        var type = ConstructedType(compilation, tree);
        var matrix = Assert.IsAssignableFrom<ArrayTypeSymbol>(Assert.Single(type.TypeArguments));
        Assert.Equal(2, matrix.Rank);
        Assert.Equal(SpecialType.System_Int32, matrix.ElementType.SpecialType);
    }

    private static NamedTypeSymbol ConstructedType(Compilation compilation, SyntaxTree tree)
    {
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        var invocation = Assert.Single(tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>());
        var model = compilation.GetSemanticModel(tree);
        return Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(invocation).Type);
    }
}
