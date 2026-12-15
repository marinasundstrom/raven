using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class NullableConversionTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExplicitGenericRecognizesSpecialTypeOrTopLevelSystemName(bool special)
    {
        var item = Type("Value");
        var wrapper = Generic(item);
        if (special)
        {
            Set(wrapper, "get_SpecialType", SpecialType.System_Nullable_T);
            Set(wrapper, "get_Name", "TargetNullable");
        }
        ((IdentityProxy)wrapper).ReadOnce.Add("get_TypeArguments");
        var result = Assert.IsType<NullableTypeSymbol>(NullableConversion.NormalizeExplicitGeneric(wrapper));
        Assert.Same(item, result.UnderlyingType);
        Assert.Equal(NullableAbiProjection.NullableValueType, result.AbiProjection);
    }

    [Fact]
    public void NestedOrUnconstructedNamedTypesRemainOrdinary()
    {
        var wrapper = Generic(Type("Value"));
        Set(wrapper, "get_ContainingType", Type("Container"));
        Assert.Same(wrapper, NullableConversion.NormalizeExplicitGeneric(wrapper));
        Set(wrapper, "get_ContainingType", null);
        Set(wrapper, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Assert.Same(wrapper, NullableConversion.NormalizeExplicitGeneric(wrapper));
    }

    [Fact]
    public void OnlyAnnotationBackedValueSubstitutionIsUnwrappedForClassification()
    {
        var item = Type("Value");
        var annotated = new NullableTypeSymbol(item, null, null, null, [], NullableAbiProjection.AnnotatedUnderlyingType);
        var wrapper = Generic(annotated);
        Assert.Same(annotated, NullableConversion.NormalizeExplicitGeneric(wrapper));
        Assert.Same(item, NullableConversion.NormalizeForClassification(wrapper));
        var stored = Wrap(item);
        var reference = Wrap(Type("Text", TypeKind.Class));
        Assert.Same(stored, NullableConversion.NormalizeForClassification(stored));
        Assert.Same(reference, NullableConversion.NormalizeForClassification(reference));
    }

    private static NamedTypeSymbol Generic(TypeSymbol argument)
    {
        var global = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(global, "get_IsGlobalNamespace", true);
        var system = Make<NamespaceSymbol>(SymbolKind.Namespace, "System");
        Set(system, "get_ContainingNamespace", global);
        var wrapper = Named("Lib", "System.Nullable");
        Set(wrapper, "get_ContainingNamespace", system);
        Set(wrapper, "get_Arity", 1);
        Set(wrapper, "get_TypeArguments", ImmutableArray.Create(argument));
        return wrapper;
    }

    [Theory]
    [InlineData(true, false, false)]
    [InlineData(true, true, true)]
    [InlineData(false, false, true)]
    [InlineData(false, true, false)]
    public void NumericLiftingPreservesDirectionAndConversionScope(bool widening, bool nullableSource, bool includeUserDefined)
    {
        var from = Type("From");
        var to = Type("To");
        var host = Host(from, to, includeUserDefined, new Conversion(isImplicit: widening, isNumeric: true));
        var conversion = NullableConversion.Classify(host, nullableSource ? Wrap(from) : from, Wrap(to), includeUserDefined);
        Assert.True(conversion.IsLifted && conversion.IsNumeric);
        Assert.Equal(widening, conversion.IsImplicit);
        Assert.Equal(!widening, conversion.IsExplicit);
        Assert.False(conversion.IsIdentity || conversion.IsReference);
    }

    [Fact]
    public void NullableUnboxingUsesStandardConversionOnly()
    {
        var from = Type("Object", TypeKind.Class);
        var to = Type("Item");
        var host = Host(from, to, false, new Conversion(isUnboxing: true));
        var conversion = NullableConversion.Classify(host, Wrap(from), Wrap(to), true);
        Assert.True(conversion.IsLifted && conversion.IsExplicit && conversion.IsUnboxing);
        Assert.False(conversion.IsReference);
    }

    [Fact]
    public void DroppingReferenceAnnotationRequiresExplicitCast()
    {
        var item = Type("Item", TypeKind.Class);
        var host = Host(item, item, false, new Conversion(isImplicit: true, isIdentity: true));
        var conversion = NullableConversion.Classify(host, Wrap(item), item, true);
        Assert.True(conversion.IsReference && conversion.IsExplicit);
        Assert.False(conversion.IsIdentity);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void LiftedUnionKeepsConstructorAndAlias(bool nullableSource)
    {
        var from = Type("Case");
        var to = Type("Union");
        var ctor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        var host = Host(from, to, true, new Conversion(isImplicit: true, isDiscriminatedUnion: true, isAlias: true, constructorSymbol: ctor));
        var conversion = NullableConversion.Classify(host, nullableSource ? Wrap(from) : from, Wrap(to), true);
        Assert.True(conversion.IsLifted && conversion.IsImplicit && conversion.IsUnion && conversion.IsAlias);
        Assert.Same(ctor, conversion.ConstructorSymbol);
    }

    [Fact]
    public void ExplicitUserDefinedOperatorRemainsExplicit()
    {
        var from = Type("From");
        var to = Type("To");
        var method = Make<MethodSymbol>(SymbolKind.Method, "op_Explicit");
        var host = Host(from, to, true, new Conversion(isUserDefined: true, methodSymbol: method));
        var conversion = NullableConversion.Classify(host, from, Wrap(to), true);
        Assert.True(conversion.IsLifted && conversion.IsExplicit && conversion.IsUserDefined);
        Assert.Same(method, conversion.MethodSymbol);
    }

    private static NullableConversionServices Host(TypeSymbol from, TypeSymbol to, bool includeUserDefined, Conversion answer)
    {
        var host = Make<NullableConversionServices>(SymbolKind.Namespace, "Services");
        Set(host, "ClassifyConversion", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(from, args![0]);
            Assert.Same(to, args[1]);
            Assert.Equal(includeUserDefined, args[2]);
            return answer;
        }));
        ((IdentityProxy)(object)host).ReadOnce.Add("ClassifyConversion");
        return host;
    }

    private static NullableTypeSymbol Wrap(TypeSymbol type) => new(type, null, null, null, []);

    private static SourceNamedTypeSymbol Type(string name, TypeKind kind = TypeKind.Struct) =>
        new(name, null, kind, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);
}
