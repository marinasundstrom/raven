using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class UnionPatternAccessorTests
{
    [Fact]
    public void PropagationResolvesAnUnspecifiedErrorCaseByOrdinalName()
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Error");
        Set(variant, "get_IsUnionCase", true);
        Set(variant, "get_IsNullable", false);
        var method = Accessor(variant);
        var carrier = Carrier(method);
        Assert.Same(method, PropagationAccessors.Find(carrier, null, "Error", null));
        Assert.Null(PropagationAccessors.Find(carrier, null, "error", null));
    }

    [Fact]
    public void PropagationPrefersTheCaseOverAnEarlierPayloadAndStopsAtTheExactMatch()
    {
        var payload = Type("Item");
        var variant = Type("Ok");
        var first = Accessor(payload);
        var exact = Accessor(variant);
        var unread = Make<MethodSymbol>(SymbolKind.Method, "TryGetValue");
        Assert.Same(exact, PropagationAccessors.Find(Carrier(first, exact, unread), variant, "Ok", payload));
        Assert.Same(first, PropagationAccessors.Find(Carrier(first), variant, "Ok", payload));
        Assert.Same(first, PropagationAccessors.Find(Carrier(first, unread), null, "Ok", payload));
    }

    [Fact]
    public void PropagationRejectsStaticNonBooleanAndUnrelatedOutputs()
    {
        var payload = Type("Item");
        var invalid = Accessor(payload);
        Set(invalid, "get_IsStatic", true);
        var wrongReturn = Accessor(payload);
        Set(wrongReturn, "get_ReturnType", Type("Unit"));
        var carrier = Carrier(invalid, wrongReturn, Accessor(payload, RefKind.Ref), Accessor(Type("Other")));
        Assert.Null(PropagationAccessors.Find(carrier, null, "Ok", payload));
        Assert.Null(PropagationAccessors.Find(carrier, payload, "Error", null));
    }

    [Fact]
    public void PropagationDoesNotConfuseClosedPayloads()
    {
        var definition = Type("Box");
        var number = Construct(definition, Type("Number"));
        var text = Construct(definition, Type("Text"));
        var wrong = Accessor(number);
        var exact = Accessor(text);
        Assert.False(PropagationAccessors.CarriesPayload(number, text));
        Assert.Null(PropagationAccessors.Find(Carrier(wrong), null, "Ok", text));
        Assert.Same(exact, PropagationAccessors.Find(Carrier(wrong, exact), null, "Ok", text));
    }

    [Fact]
    public void CarrierConstructorMatchesTheClosedMemberBeforeAnOpenFallback()
    {
        var definition = Type("Box");
        var number = Construct(definition, Type("Number"));
        var text = Construct(definition, Type("Text"));
        var wrong = Constructor(number);
        var open = Constructor(definition);
        var exact = Constructor(text);
        var union = Carrier();

        Set(union, "get_Constructors", ImmutableArray.Create(wrong, open, exact));
        Assert.True(UnionSymbolExtensions.TryGetUnionCarrierConstructor(union, text, out var selected));
        Assert.Same(exact, selected);

        Set(union, "get_Constructors", ImmutableArray.Create(wrong, open));
        Assert.True(UnionSymbolExtensions.TryGetUnionCarrierConstructor(union, text, out selected));
        Assert.Same(open, selected);

        Set(union, "get_Constructors", ImmutableArray.Create(wrong));
        Assert.False(UnionSymbolExtensions.TryGetUnionCarrierConstructor(union, text, out selected));
        Assert.Null(selected);
    }

    private static MethodSymbol Constructor(TypeSymbol input)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", input);
        var constructor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(constructor, "get_IsStatic", false);
        Set(constructor, "get_Parameters", ImmutableArray.Create(parameter));
        return constructor;
    }

    [Fact]
    public void ClosedMembersWithTheSameDefinitionRequireMatchingArguments()
    {
        var definition = Type("Box");
        var number = Construct(definition, Type("Number"));
        var text = Construct(definition, Type("Text"));
        var wrong = Accessor(number);
        var exact = Accessor(text);
        var union = Carrier(wrong, exact);

        Assert.False(UnionPatternTargets.SameMember(number, text));
        Assert.False(UnionPatternTargets.MatchesDeclaration(number, text));
        Assert.Same(exact, UnionPatternAccessors.ForBinding(null, union, text));
        Assert.Same(exact, UnionPatternAccessors.ForLowering(null, union, text));
        Assert.Null(UnionPatternAccessors.ForBinding(null, Carrier(wrong), text));
    }

    [Fact]
    public void BindingPrefersAnExactSignatureToAnOpenFallback()
    {
        var definition = Type("Box");
        var text = Construct(definition, Type("Text"));
        var open = Accessor(definition);
        var exact = Accessor(text);
        Assert.Same(exact, UnionPatternAccessors.ForBinding(null, Carrier(open, exact), text));
        Assert.Same(open, UnionPatternAccessors.ForBinding(null, Carrier(open), text));
        Assert.Null(UnionPatternAccessors.ForLowering(null, Carrier(open), text));
    }

    [Fact]
    public void UnrelatedTypesWithoutDefinitionsDoNotMatch()
    {
        var left = Type("Left");
        var right = Type("Right");
        Set(left, "get_OriginalDefinition", null);
        Set(right, "get_OriginalDefinition", null);
        Assert.Null(UnionPatternAccessors.ForBinding(null, Carrier(Accessor(left)), right));
    }

    [Theory]
    [InlineData(RefKind.Out)]
    [InlineData(RefKind.Ref)]
    public void ReadsSignatureOnceAndStopsAtFirstValidAccessor(RefKind kind)
    {
        var member = Type("Value");
        var method = Accessor(new RefTypeSymbol(member), kind);
        ((IdentityProxy)method).ReadOnce.Add("get_Parameters");
        var invalid = Accessor(member);
        Set(invalid, "get_ReturnType", member);
        var missing = Accessor(member);
        Set(missing, "get_Parameters", default(ImmutableArray<ParameterSymbol>));
        var unrelated = Make<MethodSymbol>(SymbolKind.Method, "TryGetValue");
        Set(unrelated, "get_IsStatic", true);
        var union = Carrier(unrelated, missing, invalid, Accessor(member, RefKind.In), method);
        ((IdentityProxy)union).Values.Remove("get_ConstructedFrom");
        Assert.Same(method, UnionPatternAccessors.ForBinding(null, union, member));
    }

    [Fact]
    public void FollowsConstructedOwnersWithoutRevisitingCycles()
    {
        var member = Type("Value");
        var union = Carrier();
        var definition = Type("Definition");
        Set(union, "get_ConstructedFrom", definition);
        Set(definition, "get_ConstructedFrom", union);
        ((IdentityProxy)union).ReadOnce.Add("GetMembers");
        ((IdentityProxy)definition).ReadOnce.Add("GetMembers");
        var method = Accessor(member);
        Set(member, "GetMembers", ImmutableArray.Create<Symbol>(method));
        Assert.Same(method, UnionPatternAccessors.ForBinding(null, union, member));
    }

    [Fact]
    public void LoweringLeavesProviderAccessToEmission()
    {
        var member = Type("Value");
        var carrier = Carrier(Accessor(member));
        var provider = Make<NamedTypeSymbol>(SymbolKind.Type, "IUnionMembers", TypeKind.Interface);
        Set(provider, "get_DeclaredAccessibility", Accessibility.Public);
        Set(provider, "get_Arity", 0);
        var input = Type("Input");
        Set(input, "GetMembers", ImmutableArray.Create<Symbol>(provider));
        ((IdentityProxy)carrier).Values.Remove("GetMembers");
        Assert.Null(UnionPatternAccessors.ForLowering(input, carrier, member));
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Named("Lib", "Example." + name);
        Set(type, "get_IsNullable", false);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_IsUnionCase", false);
        Set(type, "get_ConstructedFrom", type);
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        return type;
    }

    private static NamedTypeSymbol Construct(NamedTypeSymbol definition, TypeSymbol argument)
    {
        var type = Type(definition.Name);
        var parameters = ImmutableArray.Create(Parameter("T", 0));
        Set(definition, "get_IsGenericType", true);
        Set(definition, "get_TypeParameters", parameters);
        Set(type, "get_TypeParameters", parameters);
        Set(type, "get_IsGenericType", true);
        Set(type, "get_OriginalDefinition", definition);
        Set(type, "get_ConstructedFrom", definition);
        Set(type, "get_TypeArguments", ImmutableArray.Create(argument));
        return type;
    }

    private static UnionSymbol Carrier(params MethodSymbol[] methods)
    {
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        Set(union, "GetMembers", ImmutableArray.Create<Symbol>(methods));
        Set(union, "get_ConstructedFrom", union);
        Set(union, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(union, "ToFullyQualifiedMetadataName", "Example.Choice");
        return union;
    }

    private static MethodSymbol Accessor(TypeSymbol output, RefKind kind = RefKind.Out)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_RefKind", kind);
        Set(parameter, "get_Type", output);
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGetValue");
        var result = Type("Boolean");
        Set(result, "get_SpecialType", SpecialType.System_Boolean);
        Set(method, "get_IsStatic", false);
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        return method;
    }
}
