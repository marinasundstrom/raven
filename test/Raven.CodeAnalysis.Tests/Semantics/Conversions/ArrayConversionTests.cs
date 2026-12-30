using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ArrayConversionTests
{
    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void ReferenceElementDirectionRequiresCovariance(bool enabled, bool widening)
    {
        var source = ArrayOf(Element("Source"));
        var target = ArrayOf(Element("Target"));
        var host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");
        Set(host, "ClassifyStandard", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(source.ElementType, args![0]);
            Assert.Same(target.ElementType, args[1]);
            return new Conversion(isImplicit: widening, isReference: true);
        }));
        ((IdentityProxy)(object)host).ReadOnce.Add("ClassifyStandard");

        var conversion = ArrayConversion.Classify(host, source, target, enabled);
        Assert.Equal(enabled, conversion.Exists);
        Assert.Equal(enabled, conversion.IsReference);
        Assert.Equal(enabled && widening, conversion.IsImplicit);
        Assert.Equal(enabled && !widening, conversion.IsExplicit);
        Assert.False(conversion.IsIdentity);
    }

    [Theory]
    [InlineData(null, 2)]
    [InlineData(2, 3)]
    public void ImpossibleLengthsSkipElementClassification(int? sourceLength, int targetLength)
    {
        var host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");
        var element = Element("Item");
        Assert.False(ArrayConversion.Classify(host, ArrayOf(element, sourceLength), ArrayOf(element, targetLength), true).Exists);
    }

    [Fact]
    public void ValueElementsPreserveAliasesAndAllowForgettingLength()
    {
        var host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");
        var element = Element("Value", true);
        var alias = Element("Alias", true);
        Set(alias, "get_IsAlias", true);
        Set(alias, "get_UnderlyingSymbol", element);

        var source = ArrayOf(alias, 2);
        var exact = ArrayConversion.Classify(host, source, ArrayOf(element, 2), false);
        Assert.True(exact.IsIdentity);
        Assert.True(exact.IsAlias);
        var widened = ArrayConversion.Classify(host, source, ArrayOf(element), false);
        Assert.True(widened.IsImplicit);
        Assert.True(widened.IsReference);
        Assert.True(widened.IsAlias);
        Assert.False(widened.IsIdentity);
    }

    [Fact]
    public void NonReferenceConversionsCannotConvertAnArray()
    {
        var host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");
        Set(host, "ClassifyStandard", new Conversion(isImplicit: true, isNumeric: true));
        Assert.False(ArrayConversion.Classify(host, ArrayOf(Element("A")), ArrayOf(Element("B")), true).Exists);
    }

    private static ArrayTypeSymbol ArrayOf(TypeSymbol element, int? length = null) =>
        new ArrayTypeSymbolImplementation(null, element, null, null, null, [], fixedLength: length);

    private static NamedTypeSymbol Element(string name, bool value = false)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, value ? TypeKind.Struct : TypeKind.Class);
        Set(type, "get_IsValueType", value);
        return type;
    }
}
