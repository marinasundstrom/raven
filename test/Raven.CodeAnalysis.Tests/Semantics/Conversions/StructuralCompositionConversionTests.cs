using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

public sealed class StructuralCompositionConversionTests
{
    private readonly StandardConversionServices _host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void ValueAlternativeRequiresExactTypeAndExplicitExtraction(bool literal)
    {
        var value = Type("Value", TypeKind.Struct);
        var other = Type("Other", TypeKind.Struct);
        var union = Union(value, Type("Text"));
        TypeSymbol input = literal ? new LiteralTypeSymbol(value, 3, Make<AssemblySymbol>(SymbolKind.Assembly, "Source")) : value;
        var entry = Classify(input, union);
        Assert.True(entry.IsImplicit && entry.IsBoxing);
        Assert.False(entry.IsReference);
        var exit = Classify(union, value);
        Assert.True(exit.IsExplicit && exit.IsUnboxing);
        Assert.False(Classify(other, union).Exists);
        Assert.False(Classify(union, other).Exists);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void ProjectionToExactReferenceIsImplicitOnlyWhenAllAlternativesQualify(bool implements)
    {
        var face = Type("Face", TypeKind.Interface);
        var item = Type("Item");
        if (implements)
            item.SetInterfaces([face]);
        var union = Union(item, face);
        var conversion = Classify(union, face);
        Assert.True(conversion.IsReference);
        Assert.Equal(implements, conversion.IsImplicit);
        Assert.Equal(!implements, conversion.IsExplicit);
        Assert.False(Classify(union, Type("Other")).Exists);
    }

    [Fact, Trait("Target", "Shared")]
    public void WideningPreservesAllValueAndReferenceAlternatives()
    {
        var value = Type("Value", TypeKind.Struct);
        var first = Type("First");
        var second = Type("Second");
        var narrow = Union(first, value);
        var wide = Union(value, first, second);
        Assert.True(Classify(narrow, wide).IsImplicit);
        Assert.False(Classify(wide, narrow).Exists);
        Assert.True(Classify(first, wide).IsImplicit);
        Assert.False(Classify(new NullableTypeSymbol(first, null, null, null, []), wide).Exists);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(true)]
    [InlineData(false)]
    public void NeoClrEveryAlternativeMustSatisfyEveryBound(bool complete)
    {
        var a = Type("A", TypeKind.Interface);
        var b = Type("B", TypeKind.Interface);
        var first = Type("First");
        var second = Type("Second");
        first.SetInterfaces([a, b]);
        second.SetInterfaces(complete ? [a, b] : [a]);
        var union = Union(first, second);
        var intersection = IntersectionTypeSymbolImplementation.Create([a, b]);
        Assert.Equal(complete, Classify(union, intersection).IsImplicit);
        Assert.True(Classify(intersection, a).IsImplicit);
        Assert.True(Classify(intersection, Union(Type("Other"), b)).IsImplicit);
        Assert.False(Classify(a, intersection).Exists);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrBoxingDoesNotProveIntersectionMembership()
    {
        var a = Type("A", TypeKind.Interface);
        var b = Type("B", TypeKind.Interface);
        var value = Type("Value", TypeKind.Struct);
        value.SetInterfaces([a, b]);
        Assert.False(Classify(value, IntersectionTypeSymbolImplementation.Create([a, b])).Exists);
    }

    private Conversion Classify(TypeSymbol source, TypeSymbol destination) =>
        StructuralCompositionConversion.Classify(_host, source, destination);

    private static TypeSymbol Union(params TypeSymbol[] alternatives) => StructuralUnionTypeSymbolImplementation.Create(alternatives);

    private static SourceNamedTypeSymbol Type(string name, TypeKind kind = TypeKind.Class) =>
        new(name, null, kind, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);
}
