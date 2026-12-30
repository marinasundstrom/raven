using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ConversionClassifierTests
{
    private readonly ConversionClassifierServices _host = Make<ConversionClassifierServices>(SymbolKind.Namespace, "Services");

    public ConversionClassifierTests()
    {
        Set(_host, "get_UseGraphemeChar", false);
        Set(_host, "get_ErasedValueCarrierMetadataName", null);
        Set(_host, "get_SupportsFunctionReturnTypeProjection", false);
        Set(_host, "GetSpecialType", Scalar(SpecialType.System_Object));
    }

    [Fact, Trait("Target", "Shared")]
    public void FullClassifierPreservesNumericTableAndIdentityPrecedence()
    {
        var types = new Dictionary<SpecialType, NamedTypeSymbol>();
        NamedTypeSymbol Get(SpecialType kind) => types.TryGetValue(kind, out var type) ? type : types[kind] = Scalar(kind);
        NumericConversionTests.AssertFixedWidth((from, to) => Classify(Get(from), Get(to)));
    }

    [Fact, Trait("Target", "Shared")]
    public void GraphemePolicyBlocksNumericConversionInBothDirectionsButPreservesIdentity()
    {
        var character = Scalar(SpecialType.System_Char);
        var number = Scalar(SpecialType.System_Int32);
        Set(_host, "get_UseGraphemeChar", true);
        Assert.False(Classify(character, number).Exists);
        Assert.False(Classify(number, character).Exists);
        Assert.True(Classify(character, character).IsIdentity);
    }

    [Fact, Trait("Target", "Shared")]
    public void UnitAndTaskEquivalenceAreSymmetric()
    {
        var unit = Scalar(SpecialType.System_Unit);
        var empty = Scalar(SpecialType.System_Void);
        Assert.True(Classify(empty, unit).IsIdentity);
        Assert.True(Classify(unit, empty).IsIdentity);

        var task = Scalar(SpecialType.System_Threading_Tasks_Task);
        var generic = Scalar(SpecialType.System_Threading_Tasks_Task_T);
        Set(generic, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(unit));
        Assert.True(Classify(task, generic).IsIdentity);
        Assert.True(Classify(generic, task).IsIdentity);
    }

    [Fact, Trait("Target", "Shared")]
    public void IntegerZeroPrecedesOrdinaryLiteralFallback()
    {
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Lib");
        var target = new SourceNamedTypeSymbol("Status", null, TypeKind.Enum,
            Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);
        (SpecialType Type, object Value)[] cases =
        [
            (SpecialType.System_SByte, (sbyte)0), (SpecialType.System_Byte, (byte)0),
            (SpecialType.System_Int16, (short)0), (SpecialType.System_UInt16, (ushort)0),
            (SpecialType.System_Int32, 0), (SpecialType.System_UInt32, 0u),
            (SpecialType.System_Int64, 0L), (SpecialType.System_UInt64, 0UL),
            (SpecialType.System_IntPtr, (nint)0), (SpecialType.System_UIntPtr, (nuint)0)
        ];
        foreach (var (type, value) in cases)
        {
            var result = Classify(new LiteralTypeSymbol(Scalar(type), value, assembly), target);
            Assert.True(result.IsImplicit && result.IsNumeric, type.ToString());
        }
    }

    [Fact, Trait("Target", "Shared")]
    public void LiteralFallbackRetainsAliasAndOperatorPolicy()
    {
        var number = Scalar(SpecialType.System_Int32);
        var literal = new LiteralTypeSymbol(number, 256, Make<AssemblySymbol>(SymbolKind.Assembly, "Lib"));
        var alias = Named("Lib", "Example.Small");
        var target = Scalar(SpecialType.System_Byte);
        Set(alias, "get_IsAlias", true);
        Set(alias, "get_UnderlyingSymbol", target);
        Set(_host, "ClassifyConversion", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(number, args![0]);
            Assert.Same(target, args[1]);
            Assert.False((bool)args[2]!);
            return new Conversion(isNumeric: true);
        }));
        Assert.True(Classify(literal, alias) is { IsAlias: true, IsExplicit: true, IsNumeric: true });
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("Core", true)]
    [InlineData("Application", false)]
    [InlineData(null, false)]
    public void NeoCLR_ErasedValueUsesSelectedCoreAssembly(string? owner, bool expected)
    {
        var core = Make<AssemblySymbol>(SymbolKind.Assembly, "Core");
        var root = Scalar(SpecialType.System_Object);
        var carrier = Scalar(SpecialType.None);
        Set(root, "get_ContainingAssembly", owner is null ? null : core);
        Set(carrier, "get_ContainingAssembly", owner switch
        {
            "Core" => core,
            null => null,
            _ => Make<AssemblySymbol>(SymbolKind.Assembly, owner)
        });
        Set(carrier, "ToFullyQualifiedMetadataName", "System.Runtime.Value");
        Set(_host, "GetSpecialType", root);
        Set(_host, "get_ErasedValueCarrierMetadataName", "System.Runtime.Value");
        var result = Classify(carrier, Scalar(SpecialType.System_Int32));
        Assert.Equal(expected, result.Exists);
        Assert.Equal(expected, result.IsUnboxing && result.IsExplicit);
    }

    private Conversion Classify(TypeSymbol source, TypeSymbol destination) =>
        ConversionClassifier.Classify(_host, source, destination, includeUserDefined: false, isChecked: false);

    private static NamedTypeSymbol Scalar(SpecialType kind)
    {
        var type = Named("Lib", "Example." + kind);
        Set(type, "get_SpecialType", kind);
        Set(type, "get_Arity", 0);
        Set(type, "get_IsValueType", kind != SpecialType.System_Object);
        Set(type, "get_IsReferenceType", kind == SpecialType.System_Object);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        Set(type, "get_IsRefLikeType", false);
        return type;
    }
}
