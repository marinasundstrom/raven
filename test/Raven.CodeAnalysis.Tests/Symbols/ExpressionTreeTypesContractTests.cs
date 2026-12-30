using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ExpressionTreeTypesContractTests
{
    [Theory]
    [InlineData("System.Linq.Expressions", true)]
    [InlineData("Example", false)]
    [InlineData("Other.System.Linq.Expressions", false)]
    [InlineData("System.Expressions", false)]
    [InlineData("system.Linq.Expressions", false)]
    [InlineData("", false)]
    public void RecognizesOnlyTheExpressionTreeNamespace(string ns, bool expected)
    {
        var callback = Delegate();
        var wrapper = Wrapper(callback, ns);
        Assert.Equal(expected, ExpressionTreeTypes.TryGetDelegateType(wrapper, out var result));
        Assert.Same(expected ? callback : null, result);
    }

    [Theory]
    [InlineData("Expression`1", 1, false, true)]
    [InlineData("Expression", 1, false, false)]
    [InlineData("Other`1", 1, false, false)]
    [InlineData("Expression`1", 2, false, false)]
    [InlineData("Expression`1", 1, true, false)]
    public void DefinitionMustHaveTheExpectedMetadataShape(string metadataName, int arity, bool nested, bool expected)
    {
        var wrapper = Wrapper(Delegate());
        Set(wrapper, "get_MetadataName", metadataName);
        Set(wrapper, "get_Arity", arity);
        if (nested) Set(wrapper, "get_ContainingType", Make<NamedTypeSymbol>(SymbolKind.Type, "Owner"));
        Assert.Equal(expected, ExpressionTreeTypes.TryGetDelegateType(wrapper, out var result));
        Assert.Equal(expected, result is not null);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(2)]
    public void RejectsMalformedConstructedArity(int count)
    {
        var wrapper = Wrapper(Delegate());
        Set(wrapper, "get_TypeArguments", Enumerable.Repeat<TypeSymbol>(Delegate(), count).ToImmutableArray());
        Assert.False(ExpressionTreeTypes.TryGetDelegateType(wrapper, out var result));
        Assert.Null(result);
    }

    [Fact]
    public void UsesTheOriginalDefinitionIdentity()
    {
        var callback = Delegate();
        var constructed = Wrapper(callback, "Wrong");
        Set(constructed, "get_OriginalDefinition", Wrapper(callback));
        Set(constructed, "get_MetadataName", "ConstructedDisplayName");
        Assert.True(ExpressionTreeTypes.TryGetDelegateType(constructed, out var result));
        Assert.Same(callback, result);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnwrapsAliasesOnWrapperAndDelegate(bool nullable)
    {
        var callback = Delegate();
        TypeSymbol wrapper = Wrapper(Alias(callback));
        if (nullable) wrapper = new NullableTypeSymbol(wrapper, null, null, null, []);
        Assert.True(ExpressionTreeTypes.TryGetDelegateType(Alias(Alias(wrapper)), out var result));
        Assert.Same(callback, result);
    }

    [Fact]
    public void RejectsNonDelegateTypeArguments()
    {
        Assert.False(ExpressionTreeTypes.TryGetDelegateType(Wrapper(Make<NamedTypeSymbol>(SymbolKind.Type, "Ordinary", TypeKind.Class)), out var result));
        Assert.Null(result);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CallableLookupAlsoAcceptsDirectDelegates(bool wrapped)
    {
        var callback = Delegate();
        Assert.True(ExpressionTreeTypes.TryUnwrapCallableDelegate(wrapped ? Wrapper(callback) : callback, out var result));
        Assert.Same(callback, result);
        Assert.False(ExpressionTreeTypes.TryGetDelegateType(callback, out result));
        Assert.Null(result);
    }

    [Fact]
    public void NonNamedTypesAreNotExpressionTrees()
    {
        Assert.False(ExpressionTreeTypes.TryGetDelegateType(Parameter("T", 0), out var result));
        Assert.Null(result);
    }

    [Fact]
    public void OpenExpressionWrapperIsRecognizedWithoutInventingADelegate()
    {
        var wrapper = Wrapper(Parameter("TDelegate", 0));
        Assert.True(ExpressionTreeTypes.IsExpressionTreeType(wrapper));
        Assert.False(ExpressionTreeTypes.TryGetDelegateType(wrapper, out var result));
        Assert.Null(result);
        Assert.False(ExpressionTreeTypes.IsExpressionTreeType(Wrapper(Parameter("TDelegate", 0), "Example")));
    }

    [Fact]
    public void NullableDelegateArgumentDoesNotInventANonNullableCallableSignature()
    {
        var callback = new NullableTypeSymbol(Delegate(), null, null, null, []);
        Assert.False(ExpressionTreeTypes.TryGetDelegateType(Wrapper(callback), out var result));
        Assert.Null(result);
    }

    private static NamedTypeSymbol Delegate()
    {
        var callback = Make<NamedTypeSymbol>(SymbolKind.Type, "Callback", TypeKind.Delegate);
        Set(callback, "get_Arity", 0);
        Set(callback, "get_IsValueType", false);
        Set(callback, "get_IsReferenceType", true);
        Set(callback, "get_BaseType", null);
        return callback;
    }

    private static TypeSymbol Alias(TypeSymbol underlying)
    {
        var alias = Make<TypeSymbol>(SymbolKind.Type, "Alias");
        Set(alias, "get_IsAlias", true);
        Set(alias, "get_UnderlyingSymbol", underlying);
        return alias;
    }

    private static NamedTypeSymbol Wrapper(TypeSymbol callback, string ns = "System.Linq.Expressions")
    {
        var wrapper = Make<NamedTypeSymbol>(SymbolKind.Type, "Expression", TypeKind.Class);
        Set(wrapper, "get_MetadataName", "Expression`1");
        Set(wrapper, "get_Arity", 1);
        Set(wrapper, "get_IsReferenceType", true);
        Set(wrapper, "get_IsValueType", false);
        Set(wrapper, "get_BaseType", null);
        Set(wrapper, "get_TypeArguments", ImmutableArray.Create(callback));
        var parent = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(parent, "get_IsGlobalNamespace", true);
        foreach (var name in ns.Split('.', StringSplitOptions.RemoveEmptyEntries))
        {
            var next = Make<NamespaceSymbol>(SymbolKind.Namespace, name);
            Set(next, "get_IsGlobalNamespace", false);
            Set(next, "get_ContainingNamespace", parent);
            parent = next;
        }
        Set(wrapper, "get_ContainingNamespace", parent);
        return wrapper;
    }
}
