using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SpanConversionTests
{
    private readonly StandardConversionServices _host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");
    private readonly NamedTypeSymbol _item = Named("Lib", "Example.Item");
    private readonly NamedTypeSymbol _root = Named("Lib", "Example.Root");

    [Theory]
    [InlineData("array")]
    [InlineData("Span")]
    [InlineData("ReadOnlySpan")]
    public void CastUpClosesOverTheSourceElement(string shape)
    {
        TypeSymbol source = shape == "array" ? ArrayOf(_item) : Span(shape, _item);
        var target = Span("ReadOnlySpan", _root);
        var method = Make<MethodSymbol>(SymbolKind.Method, "CastUp");
        var constructed = Make<MethodSymbol>(SymbolKind.Method, "CastUp");
        Set(method, "get_IsStatic", true);
        Set(method, "get_Arity", 1);
        Set(method, "get_Parameters", ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "source")));
        Set(method, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(_item, Assert.Single(Assert.IsType<TypeSymbol[]>(Assert.Single(args!))));
            return constructed;
        }));
        Set(target, "GetMembers", ImmutableArray.Create<Symbol>(method));
        Set(_host, "ClassifyStandard", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(_item, args![0]);
            Assert.Same(_root, args[1]);
            return new Conversion(isImplicit: true, isReference: true);
        }));

        var result = SpanConversion.Classify(_host, source, target);
        Assert.True(result.IsImplicit && result.IsUserDefined);
        Assert.Same(constructed, result.MethodSymbol);
    }

    [Fact]
    public void RejectsUnknownReferenceStorageBeforeClassifyingElements()
    {
        var parameter = Parameter("T", 0);
        Set(parameter, "get_IsReferenceType", false);
        Assert.False(SpanConversion.Classify(_host, ArrayOf(parameter), Span("ReadOnlySpan", _root)).Exists);
        Assert.False(SpanConversion.Classify(_host, ArrayOf(_item), Span("ReadOnlySpan", parameter)).Exists);
    }

    [Fact]
    public void OnlyVectorsAndSystemReadOnlyTargetsParticipate()
    {
        var target = Span("ReadOnlySpan", _root);
        var nested = Span("ReadOnlySpan", _root);
        Set(nested, "get_ContainingType", _root);
        Assert.False(SpanConversion.Classify(_host, ArrayOf(_item), nested).Exists);
        Assert.False(SpanConversion.Classify(_host, ArrayOf(_item, 2), target).Exists);
        Assert.False(SpanConversion.Classify(_host, ArrayOf(_item), Span("Span", _root)).Exists);
        Assert.False(SpanConversion.Classify(_host, ArrayOf(_root), target).Exists);
        Assert.False(SpanConversion.Classify(_host, Span("Span", _item, false), target).Exists);
        Assert.False(SpanConversion.Classify(_host, ArrayOf(_item), Span("ReadOnlySpan", _root, false)).Exists);
    }

    [Theory]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void MissingCastUpOrNonCovariantConversionFallsThrough(bool implicitConversion, bool reference)
    {
        var target = Span("ReadOnlySpan", _root);
        if (implicitConversion && reference)
            Set(target, "GetMembers", ImmutableArray<Symbol>.Empty);
        Set(_host, "ClassifyStandard", new Conversion(isImplicit: implicitConversion, isReference: reference));
        Assert.False(SpanConversion.Classify(_host, ArrayOf(_item), target).Exists);
    }

    private static ArrayTypeSymbol ArrayOf(TypeSymbol element, int rank = 1)
    {
        var type = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(type, "get_ElementType", element);
        Set(type, "get_Rank", rank);
        return type;
    }

    private static NamedTypeSymbol Span(string name, TypeSymbol element, bool global = true)
    {
        var parent = Make<NamespaceSymbol>(SymbolKind.Namespace, global ? "" : "Example");
        Set(parent, "get_IsGlobalNamespace", global);
        var system = Make<NamespaceSymbol>(SymbolKind.Namespace, "System");
        Set(system, "get_ContainingNamespace", parent);
        var type = Named("Lib", "System." + name);
        Set(type, "get_ContainingNamespace", system);
        Set(type, "get_TypeArguments", ImmutableArray.Create(element));
        return type;
    }
}
