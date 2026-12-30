using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Semantics.ExtensionReceiverApplicabilityTests;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class ExtensionReceiverConstructionTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ReceiverIsReadAndConstrainedOnce(bool partialMatch)
    {
        var receiver = Reference();
        var parameter = Variable("T");
        var method = GenericMethod(parameter);
        var expected = ConstructedMethod(method, receiver);
        var services = new Services();
        var match = new ExtensionReceiverApplicability(services).MatchMethod(method, receiver, partialMatch);
        Assert.True(match.HasValue);
        Assert.Equal(partialMatch ? 0 : 1, services.Resolved.Count);
        Assert.Same(expected, match.Value.ConstructMethod(method));
        Assert.Same(parameter, Assert.Single(services.Resolved));
    }

    [Fact]
    public void PartialMatchSkipsInferenceForNonGenericMember()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        var match = new ExtensionReceiverApplicability(new Services()).MatchMethod(method, Reference(), true);
        Assert.True(match.HasValue);
        Assert.Same(method, match.Value.ConstructMethod(method));
    }

    [Fact]
    public void MissingArgumentLeavesGenericMethodOpen()
    {
        var first = Variable("T");
        var method = Method(first);
        Set(method, "get_TypeParameters", ImmutableArray.Create(first, Parameter("U", 1)));
        var match = new ExtensionReceiverApplicability(new Services()).MatchMethod(method, Reference(), false);
        Assert.True(match.HasValue);
        Assert.Same(method, match.Value.ConstructMethod(method));
    }

    [Fact]
    public void PartialMatchStillChecksConstraintsBeforeConstruction()
    {
        var variable = Variable("T");
        Set(variable, "get_ConstraintKind", TypeParameterConstraintKind.ValueType);
        var method = GenericMethod(variable);
        var match = new ExtensionReceiverApplicability(new Services()).MatchMethod(method, Reference(), true);
        Assert.True(match.HasValue);
        Assert.Same(method, match.Value.ConstructMethod(method));
    }

    [Fact]
    public void ConstructedInputInfersAgainstOriginalDefinition()
    {
        var receiver = Reference();
        var definition = GenericMethod(Variable("T"));
        var method = Method(receiver);
        Set(method, "get_OriginalDefinition", definition);
        var expected = ConstructedMethod(definition, receiver);
        var match = new ExtensionReceiverApplicability(new Services()).MatchMethod(method, receiver, false);
        Assert.True(match.HasValue);
        Assert.Same(expected, match.Value.ConstructMethod(method));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ContainerConstructionSelectsOriginalMemberOrPreservesInput(bool isStatic, bool found)
    {
        var variable = Variable("T");
        var receiver = Reference();
        var container = Make<Container>(SymbolKind.Type, "Extensions", TypeKind.Class);
        Set(container, "get_IsGenericType", true);
        Set(container, "get_TypeParameters", ImmutableArray.Create(variable));
        Set(container, "get_ConstructedFrom", container);
        Set(container, "get_ExtensionReceiverType", variable);
        ((IdentityProxy)(object)container).ReadOnce.Add("get_ExtensionReceiverType");
        var method = Method(variable);
        Set(method, "get_ContainingType", container);
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_IsExtensionMethod", !isStatic);
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        var constructed = Named("Lib", "Closed");
        Set(container, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(receiver, Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        var candidate = Make<MethodSymbol>(SymbolKind.Method, method.Name);
        Set(candidate, "get_OriginalDefinition", method);
        var field = Make<FieldSymbol>(SymbolKind.Field, method.Name);
        Set(constructed, "GetMembers", found ? ImmutableArray.Create<Symbol>(field, candidate) : ImmutableArray.Create<Symbol>(field));
        var applicability = new ExtensionReceiverApplicability(new Services());
        var match = isStatic
            ? applicability.MatchStatic(method, receiver, false)
            : applicability.MatchMethod(method, receiver, false);
        Assert.True(match.HasValue);
        Assert.Same(found ? candidate : method, match.Value.ConstructMethod(method));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void PropertyUsesAccessorSpecificParameters(bool hasGetter)
    {
        var receiver = Reference();
        var getter = hasGetter ? GenericMethod(Variable("Get")) : null;
        var setter = GenericMethod(Variable("Set"));
        var expectedGet = getter is null ? null : ConstructedMethod(getter, receiver);
        var expectedSet = ConstructedMethod(setter, receiver);
        var value = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(value, "get_Type", receiver);
        Set(expectedSet, "get_Parameters", ImmutableArray.Create(value));
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_IsExtensionProperty", true);
        Set(property, "get_GetMethod", getter);
        Set(property, "get_SetMethod", setter);
        var services = new Services();
        var match = new ExtensionReceiverApplicability(services).MatchProperty(property, receiver, false);
        Assert.True(match.HasValue);
        var result = match.Value.ConstructProperty(property);
        Assert.Same(property, result.OriginalDefinition);
        Assert.Same(expectedGet, result.GetMethod);
        Assert.Same(expectedSet, result.SetMethod);
        Assert.Same(receiver, result.Type);
        Assert.Equal(hasGetter ? 2 : 1, services.Resolved.Count);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void StaticPropertyReusesReceiverFromContainer(bool partialMatch)
    {
        var receiver = Reference();
        var parameter = Variable("T");
        var container = Make<Container>(SymbolKind.Type, "Extensions", TypeKind.Class);
        Set(container, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(container, "get_ExtensionReceiverType", parameter);
        ((IdentityProxy)(object)container).ReadOnce.Add("get_ExtensionReceiverType");
        var getter = Make<MethodSymbol>(SymbolKind.Method, "Getter");
        Set(getter, "get_ContainingType", container);
        Set(getter, "get_MethodKind", MethodKind.Ordinary);
        Set(getter, "get_IsExtensionMethod", false);
        Set(getter, "get_TypeParameters", ImmutableArray.Create(parameter));
        var expected = ConstructedMethod(getter, receiver);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_GetMethod", getter);
        Set(property, "get_SetMethod", null);
        var services = new Services();
        var match = new ExtensionReceiverApplicability(services).MatchStatic(property, receiver, partialMatch);
        Assert.True(match.HasValue);
        var result = match.Value.ConstructProperty(property);
        Assert.Same(expected, result.GetMethod);
        Assert.Same(receiver, result.Type);
        Assert.Same(parameter, Assert.Single(services.Resolved));
    }

    private static TypeParameterSymbol Variable(string name)
    {
        var variable = Parameter(name, 0);
        Set(variable, "get_ConstraintKind", TypeParameterConstraintKind.None);
        return variable;
    }

    private static MethodSymbol GenericMethod(TypeParameterSymbol parameter)
    {
        var method = Method(parameter);
        Set(method, "get_TypeParameters", ImmutableArray.Create(parameter));
        return method;
    }

    private static MethodSymbol ConstructedMethod(MethodSymbol definition, TypeSymbol receiver)
    {
        var constructed = Make<MethodSymbol>(SymbolKind.Method, definition.Name);
        Set(constructed, "get_ReturnType", receiver);
        Set(definition, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(receiver, Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        return constructed;
    }
}
