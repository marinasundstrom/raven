using Raven.CodeAnalysis.Macros;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "DotNet")]
public sealed class MacroConstraintResolutionTests
{
    private static Compilation CreateCompilation() =>
        Compilation.Create("Constraints", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

    [Fact]
    public void ClosedGenericArgumentsPreserveArrayRankAndElementType()
    {
        var type = MacroExpressionTypeFacts.ResolveConstraint(CreateCompilation(), typeof(Dictionary<string, int[,]>));
        var named = Assert.IsAssignableFrom<NamedTypeSymbol>(type);
        Assert.Equal("Dictionary", named.Name);
        Assert.Equal(SpecialType.System_String, named.TypeArguments[0].SpecialType);
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(named.TypeArguments[1]);
        Assert.Equal(2, array.Rank);
        Assert.Equal(SpecialType.System_Int32, array.ElementType.SpecialType);
    }

    [Fact]
    public void NestedTypesUseMetadataNames()
    {
        var type = MacroExpressionTypeFacts.ResolveConstraint(CreateCompilation(), typeof(Environment.SpecialFolder));
        Assert.Equal("SpecialFolder", type?.Name);
        Assert.Equal("Environment", type?.ContainingType?.Name);
    }

    [Fact]
    public void OpenTypesAndMissingReferencesHaveNoConstraint()
    {
        var compilation = CreateCompilation();
        Assert.Null(MacroExpressionTypeFacts.ResolveConstraint(compilation, typeof(List<>)));
        Assert.Null(MacroExpressionTypeFacts.ResolveConstraint(compilation, typeof(List<>).GetGenericArguments()[0].MakeArrayType()));
        Assert.Null(MacroExpressionTypeFacts.ResolveConstraint(compilation, typeof(MacroConstraintResolutionTests)));
    }
}
