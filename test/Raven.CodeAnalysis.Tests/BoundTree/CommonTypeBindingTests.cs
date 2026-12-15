using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class CommonTypeBindingTests
{
    [Fact]
    public void NumericPreferenceSkipsMissingCandidatesAndStopsAtFirstFit()
    {
        var left = Type("Byte", SpecialType.System_Byte);
        var right = Type("SByte", SpecialType.System_SByte);
        var fit = Type("Int16", SpecialType.System_Int16);
        var services = new Services((target, _) => ReferenceEquals(target, fit));
        services.Available[SpecialType.System_Int16] = fit;

        Assert.Same(fit, CommonTypeBinding.Infer(services, left, right));
        Assert.Equal(new[] { SpecialType.System_Byte, SpecialType.System_SByte, SpecialType.System_Int16 }, services.Requested);
    }

    [Fact]
    public void IdentityAndAssignmentPrecedeConversionLookup()
    {
        var left = Named("A", "Example.Left");
        var right = Named("A", "Example.Right");
        var services = new Services((target, _) => ReferenceEquals(target, right));

        Assert.Same(left, CommonTypeBinding.Infer(services, left, left));
        Assert.Same(right, CommonTypeBinding.Infer(services, left, right));
        Assert.Null(CommonTypeBinding.Infer(services, services.Error, services.Error));
    }

    [Fact]
    public void MostSpecificSharedImplicitTargetWins()
    {
        var general = Type("General");
        var specific = Type("Specific");
        var left = Type("Left");
        var right = Type("Right");
        Set(left, "GetMembers", ImmutableArray.Create<Symbol>(Conversion(general), Conversion(specific), Conversion(specific)));
        Set(right, "GetMembers", ImmutableArray.Create<Symbol>(Conversion(specific), Conversion(general)));
        var services = new Services((target, source) => ReferenceEquals(target, general) ||
            (ReferenceEquals(target, specific) && !ReferenceEquals(source, general)));

        Assert.Same(specific, CommonTypeBinding.Infer(services, left, right));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BaseCyclesTerminateAndRetainAnySharedBase(bool shared)
    {
        var left = Type("Left");
        var right = Type("Right");
        var parent = Type("Parent");
        Set(left, "get_BaseType", parent);
        Set(parent, "get_BaseType", left);
        Set(right, "get_BaseType", shared ? parent : right);
        var services = new Services((target, _) => ReferenceEquals(target, parent));

        Assert.Same(shared ? parent : null, CommonTypeBinding.Infer(services, left, right));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ProjectionUsesDeclarationMappingBeforeNameAndPreservesOpenSlots(bool mapped)
    {
        var first = Parameter("T", 0);
        var second = Parameter("E", 1);
        var definition = Make<UnionSymbol>(SymbolKind.Type, "Choice");
        Set(definition, "get_TypeParameters", ImmutableArray.Create(first, second));
        var projected = Type("Projected");
        var value = Type("Value");
        var variant = Make<MappedCase>(SymbolKind.Type, "Case");
        Set(variant, "get_Union", definition);
        Set(variant, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        Set(variant, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(value));
        Set(variant, "TryGetProjectedUnionTypeParameter", (Func<object?[]?, object?>)(args =>
        {
            args![1] = mapped ? second : null;
            return mapped;
        }));
        Set(definition, "Construct", (Func<object?[]?, object?>)(args =>
        {
            var arguments = Assert.IsType<TypeSymbol[]>(Assert.Single(args!));
            Assert.Same(mapped ? first : value, arguments[0]);
            Assert.Same(mapped ? value : second, arguments[1]);
            return projected;
        }));

        Assert.Same(projected, UnionCarrierInference.Project(variant, variant));
    }

    [Fact]
    public void SiblingCasesUseTheirCarrierBeforeLookingUpConversions()
    {
        var carrier = Make<UnionSymbol>(SymbolKind.Type, "Choice");
        var left = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "First");
        var right = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Second");
        foreach (var variant in new[] { left, right })
        {
            Set(variant, "get_IsUnion", false);
            Set(variant, "get_IsUnionCase", true);
            Set(variant, "get_Union", carrier);
            Set(variant, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        }

        Assert.Same(carrier, CommonTypeBinding.Infer(new Services((_, _) => false), left, right));
    }

    [Fact]
    public void MergeFillsComplementarySlotsWithoutChangingEitherInput()
    {
        var first = Parameter("T", 0);
        var second = Parameter("E", 1);
        var value = Type("Value");
        var error = Type("Error");
        var definition = Type("Choice");
        var left = Type("Left");
        var right = Type("Right");
        var combined = Type("Combined");
        Set(left, "get_OriginalDefinition", definition);
        Set(right, "get_OriginalDefinition", definition);
        Set(left, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(value, second));
        Set(right, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(first, error));
        Set(definition, "Construct", (Func<object?[]?, object?>)(args =>
        {
            var arguments = Assert.IsType<TypeSymbol[]>(Assert.Single(args!));
            Assert.Same(value, arguments[0]);
            Assert.Same(error, arguments[1]);
            return combined;
        }));

        Assert.Same(combined, UnionCarrierInference.Merge(left, right));
        Assert.Same(second, left.TypeArguments[1]);
        Assert.Same(first, right.TypeArguments[0]);
        Set(right, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(error, second));
        Assert.Null(UnionCarrierInference.Merge(left, right));
    }

    private static NamedTypeSymbol Type(string name, SpecialType kind = SpecialType.None)
    {
        var type = Named("A", $"Example.{name}");
        Set(type, "get_SpecialType", kind);
        Set(type, "get_Arity", 0);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        Set(type, "get_BaseType", null);
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        return type;
    }

    private static MethodSymbol Conversion(TypeSymbol target)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "op_Implicit");
        Set(method, "get_MethodKind", MethodKind.Conversion);
        Set(method, "get_IsStatic", true);
        Set(method, "get_Parameters", ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "source")));
        Set(method, "get_ReturnType", target);
        return method;
    }

    internal interface MappedCase : UnionCaseTypeSymbol, UnionCaseTypeParameterMapping { }

    private sealed class Services(Func<TypeSymbol, TypeSymbol, bool> assign) : CommonTypeServices
    {
        public TypeSymbol Error { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public Dictionary<SpecialType, TypeSymbol> Available { get; } = [];
        public List<SpecialType> Requested { get; } = [];

        public TypeSymbol NumericType(SpecialType kind)
        {
            Requested.Add(kind);
            return Available.GetValueOrDefault(kind, Error);
        }

        public bool CanAssign(TypeSymbol target, TypeSymbol source) => assign(target, source);
    }
}
