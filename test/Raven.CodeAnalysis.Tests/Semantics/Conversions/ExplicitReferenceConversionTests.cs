using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ExplicitReferenceConversionTests
{
    [Theory]
    [InlineData(true, null, true)]
    [InlineData(false, null, false)]
    [InlineData(true, 3, false)]
    public void ArrayDowncastRequiresImplementedInterfaceAndNoLengthProof(bool implemented, int? length, bool expected)
    {
        var contract = Type("Sequence", TypeKind.Interface);
        var baseType = Type("Array", TypeKind.Class);
        if (implemented)
            baseType.SetInterfaces([contract]);
        var array = new ArrayTypeSymbolImplementation(baseType, Type("Item", TypeKind.Struct),
            null, null, null, [], fixedLength: length);

        Assert.Equal(expected, ExplicitReferenceConversion.Exists(contract, array));
    }

    [Fact]
    public void InterfaceAndInheritanceChecksRemainDirectional()
    {
        var contract = Type("Sequence", TypeKind.Interface);
        var other = Type("Other", TypeKind.Interface);
        var parent = Type("Parent", TypeKind.Class);
        var child = Type("Child", TypeKind.Class);
        child.SetBaseType(parent);
        Assert.True(ExplicitReferenceConversion.Exists(parent, child));
        Assert.False(ExplicitReferenceConversion.Exists(child, parent));
        Assert.True(ExplicitReferenceConversion.Exists(contract, other));
        Assert.False(ExplicitReferenceConversion.Exists(contract, contract));
        Assert.False(ExplicitReferenceConversion.Exists(contract, Type("Value", TypeKind.Struct)));
    }

    private static SourceNamedTypeSymbol Type(string name, TypeKind kind) =>
        new(name, null, kind, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);
}
