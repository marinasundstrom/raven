using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class OperatorDeclarationRecoveryTests
{
    [Theory]
    [InlineData("static func +(a: Box, b) -> Box => a")]
    [InlineData("static func implicit(b) -> int => 0")]
    [InlineData("static func explicit(b) -> int => 0")]
    [InlineData("func +=(b) {}")]
    [InlineData("static func checked +(a: Box, b) -> Box => a")]
    [InlineData("static func checked explicit(b) -> int => 0")]
    public void MissingParameterTypePreservesSignature(string member)
    {
        var tree = SyntaxTree.ParseText($"class Box {{ {member} }}");
        var compilation = Compilation.Create("OperatorRecovery", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var declaration = tree.GetRoot().DescendantNodes().OfType<BaseMethodDeclarationSyntax>().Single();
        var parameter = declaration.ParameterList.Parameters.Last();
        var model = compilation.GetSemanticModel(tree);
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Equal(declaration.ParameterList.Parameters.Count, symbol.Parameters.Length);
        Assert.Equal(TypeKind.Error, symbol.Parameters.Last().Type.TypeKind);
        var error = Assert.Single(compilation.GetDiagnostics(), d => d.Id == CompilerDiagnostics.ParameterTypeAnnotationRequired.Id);
        Assert.Equal(parameter.Identifier.Span, error.Location.SourceSpan);
        Assert.Same(symbol, model.GetDeclaredSymbol(declaration));
    }

    [Fact]
    public void ExtensionOperatorUsesMethodOwnedReceiverParameter()
    {
        var tree = SyntaxTree.ParseText("""
            class Box<T>(val Value: T) {}
            extension BoxOps<T> for Box<T> {
                static func +(left: Box<T>, right: T) -> Box<T> => left
            }
            """);
        var compilation = Compilation.Create("GenericOperator", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var declaration = tree.GetRoot().DescendantNodes().OfType<OperatorDeclarationSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        var parameter = Assert.Single(method.TypeParameters);
        Assert.Same(method, parameter.ContainingSymbol);
        Assert.Same(parameter, method.Parameters[1].Type);
        Assert.Same(parameter, Assert.Single(Assert.IsAssignableFrom<NamedTypeSymbol>(method.ReturnType).TypeArguments));
    }
}
