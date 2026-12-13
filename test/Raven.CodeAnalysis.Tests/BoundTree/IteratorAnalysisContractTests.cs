using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IteratorAnalysisContractTests
{
    private sealed class Services : AsyncReturnTypeServices
    {
        public RuntimeIterationContract? RuntimeIterationContract => null;
        public TypeSymbol ErrorTypeSymbol { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public NamedTypeSymbol ObjectType { get; } = Named("Core", "Object");
        public NamedTypeSymbol GetSpecialType(SpecialType specialType) =>
            specialType == SpecialType.System_Object ? ObjectType : throw new InvalidOperationException();
        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName) => throw new InvalidOperationException();
    }

    [Theory]
    [InlineData(SpecialType.System_Collections_IEnumerable, IteratorMethodKind.Enumerable)]
    [InlineData(SpecialType.System_Collections_IEnumerator, IteratorMethodKind.Enumerator)]
    public void NonGenericSignaturesUseObject(SpecialType special, IteratorMethodKind expected)
    {
        var services = new Services();
        var type = Named("Core", "Sequence");
        Set(type, "get_SpecialType", special);
        var signature = IteratorAnalysis.Classify(services, type);
        Assert.Equal(expected, signature.Kind);
        Assert.Same(services.ObjectType, signature.ElementType);
    }

    [Theory]
    [InlineData("IEnumerable`1", SpecialType.System_Collections_Generic_IEnumerable_T, IteratorMethodKind.Enumerable)]
    [InlineData("IEnumerator`1", SpecialType.System_Collections_Generic_IEnumerator_T, IteratorMethodKind.Enumerator)]
    [InlineData("IAsyncEnumerable`1", SpecialType.None, IteratorMethodKind.AsyncEnumerable)]
    [InlineData("IAsyncEnumerator`1", SpecialType.None, IteratorMethodKind.AsyncEnumerator)]
    public void ConstructedSignatureUsesActualElementWithoutMetadataLookups(string name, SpecialType special, IteratorMethodKind expected)
    {
        var services = new Services();
        var definition = Named("Core", name);
        Set(definition, "get_SpecialType", special);
        Set(definition, "get_ContainingNamespace", GenericNamespace());
        var type = Named("Core", name);
        var element = Named("Core", "Element");
        Set(type, "get_OriginalDefinition", definition);
        Set(type, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(element));
        var signature = IteratorAnalysis.Classify(services, type);
        Assert.Equal(expected, signature.Kind);
        Assert.Same(element, signature.ElementType);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Assert.Same(services.ErrorTypeSymbol, IteratorAnalysis.Classify(services, type).ElementType);
    }

    [Theory]
    [InlineData("IAsyncEnumerable`1")]
    [InlineData("IAsyncEnumerator`1")]
    public void NestedOrWrongNamespaceLookalikesAreNotAsyncIterators(string name)
    {
        var type = Named("Core", name);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_ContainingNamespace", GenericNamespace());
        Set(type, "get_ContainingType", Named("Core", "Container"));
        Assert.Equal(IteratorMethodKind.None, IteratorAnalysis.Kind(type));
        Assert.False(AsyncReturnTypeUtilities.IsValidAsyncReturnType(type));
        Set(type, "get_ContainingType", null);
        Set(type, "get_ContainingNamespace", GenericNamespace("Other"));
        Assert.Equal(IteratorMethodKind.None, IteratorAnalysis.Kind(type));
        Assert.False(AsyncReturnTypeUtilities.IsValidAsyncReturnType(type));
    }

    [Fact]
    public void MissingAndNonIteratorTypesDoNotResolveFrameworkDefinitions()
    {
        var services = new Services();
        foreach (var type in new TypeSymbol?[] { null, services.ErrorTypeSymbol, Named("Core", "Other") })
        {
            var signature = IteratorAnalysis.Classify(services, type);
            Assert.Equal(IteratorMethodKind.None, signature.Kind);
            Assert.Same(services.ErrorTypeSymbol, signature.ElementType);
        }
    }

    [Fact]
    public void DetectionIncludesYieldExpressionsAndStatementsButSkipsNestedFunctions()
    {
        var type = Named("Core", "Item");
        var value = new BoundDefaultValueExpression(type);
        var expression = new BoundYieldExpression(value, type, IteratorMethodKind.Enumerable, type);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Nested");
        var lambda = new BoundFunctionExpression([], type, expression, method, type, [], []);
        var nested = new BoundBlockStatement([new BoundFunctionStatement(method), new BoundExpressionStatement(lambda)]);
        Assert.False(IteratorAnalysis.ContainsYield(nested));
        Assert.True(IteratorAnalysis.ContainsYield(new BoundBlockStatement([nested, new BoundExpressionStatement(expression)])));
        var statement = new BoundYieldStatement(value, type, IteratorMethodKind.AsyncEnumerable, ForIterationInfo.ForNonGeneric(type));
        Assert.True(IteratorAnalysis.ContainsYield(new BoundBlockStatement([new BoundBlockStatement([statement])])));
    }

    private static NamespaceSymbol GenericNamespace(string root = "System")
    {
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(ns, "get_IsGlobalNamespace", true);
        foreach (var segment in new[] { root, "Collections", "Generic" })
        {
            var child = Make<NamespaceSymbol>(SymbolKind.Namespace, segment);
            Set(child, "get_ContainingNamespace", ns);
            Set(child, "get_IsGlobalNamespace", false);
            ns = child;
        }
        return ns;
    }
}
