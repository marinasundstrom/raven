using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class DiscriminatedUnionConversionTests
{
    private readonly StandardConversionServices _host = Make<StandardConversionServices>(SymbolKind.Namespace, "Services");
    private readonly NamedTypeSymbol _number = Named("Lib", "Example.Number");
    private readonly NamedTypeSymbol _other = Named("Lib", "Example.Other");

    [Fact]
    public void ExactConstructorWinsWithoutClassifyingWidening()
    {
        var exact = Candidate(_number);
        var target = Carrier(Candidate(_other), exact);
        Set(_number, "get_IsValueType", true);
        Set(_number, "get_Arity", 0);
        Set(_number, "get_IsUnionCase", false);
        var result = DiscriminatedUnionConversion.Classify(_host, _number, target);
        Assert.True(result is { IsUnion: true, IsImplicit: true });
        Assert.Same(exact, result.Value.ConstructorSymbol);
    }

    [Fact]
    public void ProviderExactMatchPrecedesWideningAndRejectsDuplicateExactMatches()
    {
        var exact = Candidate(_number);
        var other = Candidate(_other);
        Assert.Same(exact, DiscriminatedUnionConversion.FindFactory(_host, _number, [other, exact]));
        Assert.Null(DiscriminatedUnionConversion.FindFactory(_host, _number, [exact, other, Candidate(_number)]));
    }

    [Fact]
    public void ProviderRequiresOneImplicitFallback()
    {
        Set(_host, "ClassifyStandard", (Func<object?[]?, object?>)(args =>
            new Conversion(isImplicit: ReferenceEquals(args![1], _other), isNumeric: true)));
        var implicitFactory = Candidate(_other);
        var explicitFactory = Candidate(Named("Lib", "Example.Third"));
        Assert.Same(implicitFactory, DiscriminatedUnionConversion.FindFactory(_host, _number, [explicitFactory, implicitFactory]));
        Assert.Null(DiscriminatedUnionConversion.FindFactory(_host, _number, [implicitFactory, Candidate(_other)]));
        Assert.Null(DiscriminatedUnionConversion.FindFactory(_host, _number, [explicitFactory]));
    }

    [Fact]
    public void OpenCaseSlotsAreCompatibleButConflictingConcreteSlotsStopClassification()
    {
        var definition = Carrier();
        var source = Carrier();
        var target = Carrier();
        Set(source, "get_OriginalDefinition", definition);
        Set(target, "get_OriginalDefinition", definition);
        Set(source, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(_number, Parameter("E", 1)));
        Set(target, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(_number, _other));
        var variant = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Ok");
        Set(variant, "get_Union", source);
        Set(variant, "get_IsUnionCase", true);
        Set(variant, "get_IsValueType", false);
        Set(variant, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Assert.True(DiscriminatedUnionConversion.MatchesCase(variant, target));
        Set(target, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(_other, _number));
        Assert.False(DiscriminatedUnionConversion.MatchesCase(variant, target));
        Assert.True(DiscriminatedUnionConversion.Classify(_host, variant, target) is { Exists: false });
    }

    [Fact]
    public void UnrelatedTypesLeaveOtherConversionRulesAvailable()
    {
        Set(_number, "get_IsValueType", false);
        Set(_number, "get_IsUnion", false);
        Set(_other, "get_IsUnion", false);
        Assert.Null(DiscriminatedUnionConversion.Classify(_host, _number, _other));
    }

    private static UnionSymbol Carrier(params MethodSymbol[] constructors)
    {
        var type = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Struct);
        Set(type, "get_IsUnion", true);
        Set(type, "get_Constructors", constructors.ToImmutableArray());
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        return type;
    }

    private static MethodSymbol Candidate(TypeSymbol input)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", input);
        var candidate = Make<MethodSymbol>(SymbolKind.Method, "Create");
        Set(candidate, "get_IsStatic", false);
        Set(candidate, "get_Parameters", ImmutableArray.Create(parameter));
        return candidate;
    }
}
