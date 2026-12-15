using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ImplicitReferenceConversionTests
{
    private readonly StandardConversionServices _host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");

    [Theory]
    [InlineData(VarianceKind.Out, true)]
    [InlineData(VarianceKind.In, true)]
    [InlineData(VarianceKind.None, false)]
    public void DelegateVarianceUsesTheDeclaredDirection(VarianceKind variance, bool expected)
    {
        var definition = Type("Callback", TypeKind.Delegate);
        definition.SetTypeParameters([Parameter(definition, "T", variance)]);
        var first = Type("Source");
        var second = Type("Target");
        if (expected)
        {
            Set(_host, "ClassifyStandard", (Func<object?[]?, object?>)(args =>
            {
                Assert.Same(variance == VarianceKind.Out ? first : second, args![0]);
                Assert.Same(variance == VarianceKind.Out ? second : first, args[1]);
                return new Conversion(isImplicit: true, isReference: true);
            }));
        }

        Assert.Equal(expected, ImplicitReferenceConversion.Exists(_host,
            definition.Construct(first), definition.Construct(second)));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CyclicConstraintsStillFindIndependentClassBounds(bool hasBound)
    {
        var owner = Type("Owner");
        var first = Parameter(owner, "T");
        var second = Parameter(owner, "U");
        var parent = Type("Parent");
        var child = Type("Child");
        child.SetBaseType(parent);
        first.SetConstraintTypes([second]);
        second.SetConstraintTypes(hasBound ? [first, child] : [first]);

        Assert.Equal(hasBound, ImplicitReferenceConversion.Exists(_host, first, parent));
        Assert.False(ImplicitReferenceConversion.Exists(_host, parent, child));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnconstrainedParameterCannotEstablishReferenceVariance(bool constrained)
    {
        var definition = Type("Producer", TypeKind.Delegate);
        definition.SetTypeParameters([Parameter(definition, "T", VarianceKind.Out)]);
        var parameter = Parameter(Type("Owner"), "U");
        var root = Type("Root");
        if (constrained)
            parameter.SetConstraintTypes([root]);

        Set(_host, "ClassifyStandard", new Conversion(isImplicit: true, isReference: true));
        Assert.Equal(constrained, ImplicitReferenceConversion.Exists(_host,
            definition.Construct(parameter), definition.Construct(root)));
        var source = new ArrayTypeSymbolImplementation(null, parameter, null, null, null, []);
        var destination = new ArrayTypeSymbolImplementation(null, root, null, null, null, []);
        Assert.Equal(constrained, ArrayConversion.Classify(_host, source, destination, true).Exists);
    }

    private static SourceTypeParameterSymbol Parameter(NamedTypeSymbol owner, string name, VarianceKind variance = VarianceKind.None) =>
        new(name, owner, null, null, [], [], name == "U" ? 1 : 0, TypeParameterConstraintKind.None, [], variance);

    private static SourceNamedTypeSymbol Type(string name, TypeKind kind = TypeKind.Class) =>
        new(name, null, kind, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);
}
