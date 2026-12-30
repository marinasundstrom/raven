using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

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

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void LambdaInferenceNormalizesLiteralsAndUsesDelegatedElementTypes(bool async)
    {
        var item = Named("Core", "Item");
        Set(item, "get_IsUnion", false);
        Set(item, "get_IsUnionCase", false);
        var literal = new LiteralTypeSymbol(item, 42, Make<AssemblySymbol>(SymbolKind.Assembly, "Owner"));
        var services = InferenceServices(async, item, out var sequence);
        var kind = async ? IteratorMethodKind.AsyncEnumerable : IteratorMethodKind.Enumerable;
        var direct = new BoundYieldExpression(new BoundDefaultValueExpression(literal), item, kind, item);
        var delegated = new BoundYieldStatement(new BoundDefaultValueExpression(Named("Core", "Collection")),
            item, kind, ForIterationInfo.ForNonGeneric(item));
        var body = new BoundBlockExpression([delegated, new BoundExpressionStatement(direct), delegated], item);

        Assert.Same(sequence, IteratorAnalysis.InferLambdaReturnType(services, direct, async));
        Assert.Same(sequence, IteratorAnalysis.InferLambdaReturnType(services, delegated, async));
        Assert.Same(sequence, IteratorAnalysis.InferLambdaReturnType(services, body, async));
        Assert.True(IteratorAnalysis.ContainsYield(body));
    }

    [Fact]
    public void LambdaInferenceSkipsNestedYieldsWithoutResolvingDefinitions()
    {
        var type = Named("Core", "Item");
        var expression = new BoundYieldExpression(new BoundDefaultValueExpression(type), type, IteratorMethodKind.Enumerable, type);
        var lambda = new BoundFunctionExpression([], type, expression, Make<MethodSymbol>(SymbolKind.Method, "Nested"), type, [], []);
        Assert.Null(IteratorAnalysis.InferLambdaReturnType(new Services(), lambda, false));
        Assert.False(IteratorAnalysis.ContainsYield(lambda));
    }

    [Fact]
    public void LambdaInferenceDistinguishesUnusableYieldsFromMissingDefinitions()
    {
        var error = Make<NamedTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        var body = new BoundYieldStatement(new BoundDefaultValueExpression(error), error, IteratorMethodKind.AsyncEnumerable);
        var fallback = Named("Core", "Object");
        var services = InferenceServices(true, fallback, out var sequence);
        Assert.Same(sequence, IteratorAnalysis.InferLambdaReturnType(services, body, true));

        Set(services, "get_ErrorTypeSymbol", error);
        Set(services, "GetTypeByMetadataName", null);
        Assert.Same(error, IteratorAnalysis.InferLambdaReturnType(services, body, true));
        Set(services, "GetSpecialType", error);
        Assert.Same(error, IteratorAnalysis.InferLambdaReturnType(services, body, false));
    }

    private static AsyncReturnTypeServices InferenceServices(bool async, NamedTypeSymbol expected, out NamedTypeSymbol sequence)
    {
        var services = Make<AsyncReturnTypeServices>(SymbolKind.Type, "Services");
        var definition = Named("Core", "Sequence");
        var constructed = Named("Core", "SequenceOfItem");
        sequence = constructed;
        Set(definition, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(expected, Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        Set(services, "GetSpecialType", (Func<object?[]?, object?>)(args => (SpecialType)args![0]! switch
        {
            SpecialType.System_Object => expected,
            SpecialType.System_Collections_Generic_IEnumerable_T when !async => definition,
            _ => throw new InvalidOperationException()
        }));
        if (async)
        {
            Set(services, "GetTypeByMetadataName", (Func<object?[]?, object?>)(args =>
            {
                Assert.Equal("System.Collections.Generic.IAsyncEnumerable`1", args![0]);
                return definition;
            }));
        }
        return services;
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
