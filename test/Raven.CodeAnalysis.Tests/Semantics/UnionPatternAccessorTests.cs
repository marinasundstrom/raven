using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class UnionPatternAccessorTests
{
    [Fact]
    public void ExplicitExtractionRequiresTheRequestedClosedOutputType()
    {
        var definition = Type("Box");
        var first = Accessor(Construct(definition, Type("Number")));
        var text = Construct(definition, Type("Text"));
        var second = Accessor(text);
        var carrier = Carrier(first, second);

        Assert.Same(second, DiscriminatedUnionConversion.FindExtractor(carrier, text));
        Assert.Null(DiscriminatedUnionConversion.FindExtractor(carrier, Construct(definition, Type("Other"))));
    }

    [Fact]
    public void ExplicitExtractionSkipsPrivateAndRefAccessors()
    {
        var member = Type("Item");
        var hidden = Accessor(member);
        Set(hidden, "get_DeclaredAccessibility", Accessibility.Private);
        Assert.Null(DiscriminatedUnionConversion.FindExtractor(Carrier(hidden, Accessor(member, RefKind.Ref)), member));
    }

    [Fact]
    public void NominalCaseReadsPayloadsDirectlyInSourceOrder()
    {
        var services = new PatternServices();
        var first = Type("First");
        var second = Type("Second");
        var carrier = WithCase(first, second);
        var syntax = SyntaxTree.ParseText("let result = value is Item(let left, let right)").GetRoot()
            .DescendantNodes().OfType<NominalDeconstructionPatternSyntax>().Single();
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundCasePattern>(UnionCasePatternBinding.TryBind(services, diagnostics,
            "Item", null, carrier, [], null, syntax.Type.GetLocation(), syntax.ArgumentList.GetLocation(), false, syntax));
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal(2, result.Arguments.Length);
        Assert.Same(first, result.Arguments[0].Type);
        Assert.Same(second, result.Arguments[1].Type);
        Assert.Equal(syntax.ArgumentList.Arguments.Select(e => e.Pattern.Span), services.BoundSpans);
    }

    [Fact]
    public void InferenceUsesUniqueClosedMemberEvenWhenDefinitionIsVisibleTwice()
    {
        var definition = Type("Box");
        var number = Construct(definition, Type("Number"));
        var accessor = Accessor(number);
        var union = Members(accessor, Type("Other"), number);
        var services = new Lookup(null, definition, definition);
        var result = UnionMemberPatternBinding.Resolve(services, MemberSyntax("Box"), union);
        Assert.Same(number, result?.Member);
        Assert.Same(accessor, result?.Accessor);
        Assert.Equal(1, services.Searches);
        Assert.Equal(0, services.Resolutions);
    }

    [Theory]
    [InlineData("Box", 1)]
    [InlineData("Box<string>", 0)]
    [InlineData("Library.Box<string>", 0)]
    public void MultipleClosedMembersRequireResolution(string syntax, int searches)
    {
        var definition = Type("Box");
        var number = Construct(definition, Type("Number"));
        var text = Construct(definition, Type("Text"));
        var accessor = Accessor(text);
        var union = Members(accessor, number, text);
        var services = new Lookup(text, definition);
        var result = UnionMemberPatternBinding.Resolve(services, MemberSyntax(syntax), union);
        Assert.Same(text, result?.Member);
        Assert.Same(accessor, result?.Accessor);
        Assert.Equal(searches, services.Searches);
        Assert.Equal(1, services.Resolutions);
    }

    [Fact]
    public void UnresolvedAmbiguousMemberDoesNotUseFirstAccessor()
    {
        var definition = Type("Box");
        var first = Construct(definition, Type("Number"));
        var second = Construct(definition, Type("Text"));
        var union = Members(Accessor(first), first, second);
        var services = new Lookup(Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error), definition);
        Assert.Null(UnionMemberPatternBinding.Resolve(services, MemberSyntax("Box"), union));
        Assert.Equal(1, services.Resolutions);
    }

    private static TypeSyntax MemberSyntax(string type)
        => SyntaxTree.ParseText($"let result = value is {type}(_)").GetRoot().DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>().Single().Type;

    private static UnionSymbol Members(MethodSymbol accessor, params TypeSymbol[] members)
    {
        var union = Carrier(accessor);
        Set(union, "get_IsNullable", false);
        Set(union, "get_IsUnion", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray<UnionCaseTypeSymbol>.Empty);
        Set(union, "get_MemberTypes", members.ToImmutableArray());
        ((IdentityProxy)union).ReadOnce.Add("get_MemberTypes");
        return union;
    }

    private sealed class Lookup(TypeSymbol? resolved, params NamedTypeSymbol[] candidates) : UnionMemberLookupServices
    {
        public int Searches { get; private set; }
        public int Resolutions { get; private set; }

        public IEnumerable<NamedTypeSymbol> Candidates(string name)
        {
            Assert.Equal("Box", name);
            Searches++;
            return candidates;
        }

        public TypeSymbol ResolveMemberType(TypeSyntax syntax)
        {
            Resolutions++;
            return resolved ?? throw new InvalidOperationException();
        }
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(false, false)]
    public void OnlyUnitCanSupplyAnImplicitPayload(bool bare, bool unit)
    {
        var services = new PatternServices();
        var payload = unit ? services.UnitType : Type("Number");
        var union = WithCase(payload);
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundCasePattern>(UnionCasePatternBinding.TryBind(services, diagnostics,
            "Item", null, union, [], null, Location.None, Location.None, bare));
        Assert.Empty(services.Expected);
        var argument = Assert.Single(result.Arguments);
        if (unit)
        {
            Assert.True(diagnostics.IsEmpty);
            var constant = Assert.IsType<BoundConstantPattern>(argument);
            Assert.Same(payload, Assert.IsType<BoundUnitExpression>(constant.Expression).Type);
        }
        else
        {
            Assert.Equal("RAV2106", Assert.Single(diagnostics.AsEnumerable()).Id);
            Assert.Same(payload, argument.Type);
            Assert.Equal(BoundExpressionReason.TypeMismatch, Assert.IsType<BoundDiscardPattern>(argument).Reason);
        }
    }

    [Theory]
    [InlineData(0, 0)]
    [InlineData(1, 2)]
    [InlineData(2, 1)]
    [InlineData(2, 2)]
    public void CaseArgumentsBindOnceInSourceOrderAndRecoverArity(int supplied, int required)
    {
        var services = new PatternServices();
        var payloads = new[] { Type("First"), Type("Second") }.Take(required).ToArray();
        var union = WithCase(payloads);
        var syntax = SyntaxTree.ParseText("let (x, y) = value").GetRoot().DescendantNodes()
            .OfType<PositionalPatternSyntax>().Single();
        var arguments = syntax.Elements.Select(e => e.Pattern).Take(supplied).ToImmutableArray();
        var diagnostics = new DiagnosticBag();
        var result = Assert.IsType<BoundCasePattern>(UnionCasePatternBinding.TryBind(services, diagnostics,
            "Item", union, null, arguments, null, Location.None, syntax.GetLocation(), false));
        Assert.Equal(Math.Max(supplied, required), result.Arguments.Length);
        Assert.Equal(supplied, services.Expected.Count);
        for (var i = 0; i < supplied; i++)
            Assert.Same(i < required ? payloads[i] : null, services.Expected[i]);
        if (required == supplied)
            Assert.True(diagnostics.IsEmpty);
        else
        {
            var diagnostic = Assert.Single(diagnostics.AsEnumerable());
            Assert.Equal("RAV2106", diagnostic.Id);
            Assert.Equal(syntax.Span, diagnostic.Location.SourceSpan);
        }
        Assert.Same(result.CaseSymbol, result.Designator!.Type);
    }

    [Fact]
    public void MissingBareIdentifierFallsThroughToConstantLookup()
    {
        var services = new PatternServices();
        var diagnostics = new DiagnosticBag();
        Assert.Null(UnionCasePatternBinding.TryBind(services, diagnostics, "Other", null, WithCase(),
            [], null, Location.None, Location.None, true));
        Assert.True(diagnostics.IsEmpty);
    }

    [Fact]
    public void ProjectionPreservesUnmappedPrefixAndUsesCarrierParameterNames()
    {
        var variant = Type("Item");
        var first = Parameter("Local", 0);
        var second = Parameter("T", 1);
        Set(variant, "get_IsGenericType", true);
        Set(variant, "get_TypeParameters", ImmutableArray.Create(first, second));
        var carrier = Type("Choice");
        var number = Type("Number");
        Set(carrier, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        Set(carrier, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(number));
        var constructed = Type("Projected");
        Set(variant, "Construct", new Func<object?[]?, object?>(args =>
        {
            var projected = Assert.IsType<TypeSymbol[]>(Assert.Single(args!));
            Assert.Same(first, projected[0]);
            Assert.Same(number, projected[1]);
            return constructed;
        }));
        Assert.Same(constructed, UnionCasePatternBinding.Project(variant, carrier));
    }

    private static UnionSymbol WithCase(params TypeSymbol[] payloads)
    {
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Item");
        Set(variant, "get_IsUnionCase", true);
        Set(variant, "get_IsNullable", false);
        Set(variant, "get_ConstructorParameters", payloads.Select(type =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, type.Name);
            Set(parameter, "get_Type", type);
            return parameter;
        }).ToImmutableArray());
        var union = Carrier(Accessor(variant));
        Set(union, "get_IsNullable", false);
        Set(union, "get_IsUnion", true);
        Set(union, "get_DeclaredCaseTypes", ImmutableArray.Create(variant));
        return union;
    }

    private sealed class PatternServices : UnionCasePatternServices
    {
        public TypeSymbol ErrorType { get; } = Type("Error");
        public TypeSymbol UnitType { get; } = Type("Unit");
        public List<TypeSymbol?> Expected { get; } = [];
        public List<Raven.CodeAnalysis.Text.TextSpan> BoundSpans { get; } = [];

        public PatternServices() => Set(UnitType, "get_SpecialType", SpecialType.System_Unit);

        public BoundPattern BindArgument(PatternSyntax syntax, TypeSymbol? expected)
        {
            Expected.Add(expected);
            BoundSpans.Add(syntax.Span);
            return new BoundDiscardPattern(expected ?? ErrorType);
        }

        public BoundDesignator BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
            => new BoundDiscardDesignator(type);
    }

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
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        return method;
    }
}
