using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class DelegateSignatureTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void MissingParameterTypeSurvivesDiscovery(bool nested, bool queryFirst)
    {
        var (compilation, declaration, model) = Create("value, count: int", nested);
        var early = queryFirst ? GetInvoke(model, declaration) : null;
        var error = Assert.Single(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal(CompilerDiagnostics.ParameterTypeAnnotationRequired.Id, error.Id);
        Assert.Equal(declaration.ParameterList.Parameters[0].Identifier.Span, error.Location.SourceSpan);
        var invoke = GetInvoke(model, declaration);
        if (early is not null)
            Assert.Same(early, invoke);
        Assert.Equal(TypeKind.Error, invoke.Parameters[0].Type.TypeKind);
        Assert.Equal(SpecialType.System_Int32, invoke.Parameters[1].Type.SpecialType);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void WritableParametersAndRuntimeMembersAreConsistent(bool nested)
    {
        var (compilation, declaration, model) = Create("ref a: int, out b: int, in c: int, d: int", nested);
        var invoke = GetInvoke(model, declaration);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Same(invoke, GetInvoke(model, declaration));
        Assert.Single(invoke.ContainingType!.GetMembers(".ctor"));
        Assert.Equal(new[] { true, true, false, false }, invoke.Parameters.Select(p => p.IsMutable));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ScopedValueRequiresRefLikeTypeAfterDiscovery(bool nested)
    {
        var (compilation, declaration, model) = Create("scoped value: int", nested);
        GetInvoke(model, declaration);
        var error = Assert.Single(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal(CompilerDiagnostics.ScopedModifierRequiresRefLikeTypeOrReference.Id, error.Id);
        Assert.Equal(declaration.ParameterList.Parameters[0].ScopedKeyword.Span, error.Location.SourceSpan);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RequiredAfterOptionalIsDiagnosedAfterDiscovery(bool nested)
    {
        var (compilation, declaration, model) = Create("value: int = 42, count: int", nested);
        var invoke = GetInvoke(model, declaration);
        var error = Assert.Single(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.Equal(CompilerDiagnostics.OptionalParameterMustBeTrailing.Id, error.Id);
        Assert.Equal(declaration.ParameterList.Parameters[1].Identifier.Span, error.Location.SourceSpan);
        Assert.Equal(42, invoke.Parameters[0].ExplicitDefaultValue);
        Assert.False(invoke.Parameters[1].IsOptional);
    }

    private static MethodSymbol GetInvoke(SemanticModel model, DelegateDeclarationSyntax syntax)
    {
        var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(syntax));
        return Assert.Single(symbol.GetMembers("Invoke").OfType<MethodSymbol>());
    }

    private static (Compilation, DelegateDeclarationSyntax, SemanticModel) Create(string parameters, bool nested)
    {
        var source = $"delegate Transform({parameters}) -> int";
        var tree = SyntaxTree.ParseText(nested ? $"class Container {{ {source} }}" : source);
        var compilation = Compilation.Create("DelegateSignature", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var syntax = tree.GetRoot().DescendantNodes().OfType<DelegateDeclarationSyntax>().Single();
        return (compilation, syntax, compilation.GetSemanticModel(tree));
    }
}
