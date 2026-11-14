using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class MethodReceiverConstructionContractTests
{
    [Fact]
    public void ErrorReceiverLeavesOriginalMethodUntouched()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Pick");
        Assert.False(MethodReceiverConstruction.TryConstruct(method,
            Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error), new Services(), out var result));
        Assert.Same(method, result);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void NongenericOrMissingOwnerLeavesMethodUntouched(bool hasOwner, bool generic)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Pick");
        var owner = Type("Owner");
        Set(owner, "get_IsGenericType", generic);
        Set(method, "get_ContainingType", hasOwner ? owner : null);
        Assert.False(MethodReceiverConstruction.TryConstruct(method, Type("Receiver"), new Services(), out var result));
        Assert.Same(method, result);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SameGenericDefinitionSelectsMatchingOriginalMember(bool constructedInput)
    {
        var parameter = Parameter("T", 0);
        var owner = GenericOwner(parameter);
        var method = Method(owner);
        var receiver = Type("Receiver");
        Set(receiver, "get_ConstructedFrom", owner);
        var expected = Method(receiver);
        Set(expected, "get_OriginalDefinition", method);
        var unrelated = Make<FieldSymbol>(SymbolKind.Field, "Pick");
        Set(receiver, "GetMembers", ImmutableArray.Create<Symbol>(unrelated, expected));
        var input = constructedInput ? expected : method;
        Assert.True(MethodReceiverConstruction.TryConstruct(input, receiver, new Services(), out var result));
        Assert.Same(expected, result);
    }

    [Fact]
    public void MissingMatchingMemberKeepsInputMethod()
    {
        var owner = GenericOwner(Parameter("T", 0));
        var method = Method(owner);
        var receiver = Type("Receiver");
        Set(receiver, "get_ConstructedFrom", owner);
        Assert.False(MethodReceiverConstruction.TryConstruct(method, receiver, new Services(), out var result));
        Assert.Same(method, result);
    }

    [Theory]
    [InlineData(false, true)]
    [InlineData(true, true)]
    [InlineData(false, false)]
    public void InheritedGenericOwnerIsReconstructedFromReceiverEvidence(bool throughInterface, bool validConstruction)
    {
        var parameter = Parameter("T", 0);
        var owner = GenericOwner(parameter);
        var method = Method(owner);
        var value = Type("Value");
        var constructedOwner = Type("Constructed");
        if (throughInterface)
        {
            Set(owner, "get_TypeKind", TypeKind.Interface);
            Set(constructedOwner, "get_TypeKind", TypeKind.Interface);
        }
        Set(constructedOwner, "get_ConstructedFrom", owner);
        Set(constructedOwner, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(value));
        var expected = Method(constructedOwner);
        Set(expected, "get_OriginalDefinition", method);
        Set(constructedOwner, "GetMembers", ImmutableArray.Create<Symbol>(expected));
        var constructions = 0;
        Set(owner, "Construct", new Func<object?[]?, object?>(arguments =>
        {
            constructions++;
            Assert.Same(value, Assert.Single((TypeSymbol[])arguments![0]!));
            return validConstruction ? constructedOwner : Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        }));
        var receiver = Type("Derived");
        if (throughInterface)
            Set(receiver, "get_AllInterfaces", ImmutableArray.Create(constructedOwner));
        else
            Set(receiver, "get_BaseType", constructedOwner);
        Assert.Equal(validConstruction, MethodReceiverConstruction.TryConstruct(method, receiver, new Services(), out var result));
        Assert.Same(validConstruction ? expected : method, result);
        Assert.Equal(1, constructions);
    }

    [Fact]
    public void MissingInferenceEvidenceDoesNotConstructAnOwner()
    {
        var owner = GenericOwner(Parameter("T", 0));
        var method = Method(owner);
        Assert.False(MethodReceiverConstruction.TryConstruct(method, Type("Unrelated"), new Services(), out var result));
        Assert.Same(method, result);
    }

    private static NamedTypeSymbol GenericOwner(TypeParameterSymbol parameter)
    {
        var owner = Type("Owner");
        Set(owner, "get_IsGenericType", true);
        Set(owner, "get_TypeParameters", ImmutableArray.Create(parameter));
        Set(owner, "get_Arity", 1);
        return owner;
    }

    private static MethodSymbol Method(NamedTypeSymbol owner)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Pick");
        Set(method, "get_ContainingType", owner);
        return method;
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Named("A", name);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_Arity", 0);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsClosed", false);
        Set(type, "get_IsUnboundGenericType", false);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsNullable", false);
        return type;
    }

    private sealed class Services : TypeInferenceMatchingServices
    {
        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => throw new InvalidOperationException("Unexpected special type lookup.");
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) ? new Conversion(isImplicit: true, isIdentity: true) : Conversion.None;
    }
}
