using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearPatternComparisonsTests
{
    [Theory]
    [InlineData(SpecialType.System_Int32)]
    [InlineData(SpecialType.System_Int64)]
    [InlineData(SpecialType.System_UInt32)]
    [InlineData(SpecialType.System_UInt64)]
    [InlineData(SpecialType.System_Single)]
    [InlineData(SpecialType.System_Double)]
    public void NumericComparisonsRequireMatchingOperandTypes(SpecialType width)
    {
        var input = Primitive(width);
        var other = Primitive(width == SpecialType.System_Int32 ? SpecialType.System_Int64 : SpecialType.System_Int32);
        foreach (var op in Enum.GetValues<BoundComparisonPatternOperator>())
        {
            var value = new BoundDefaultValueExpression(input);
            Assert.True(LinearPatternComparisons.TryNumeric(input, new(input, op, value), out _));
            Assert.False(LinearPatternComparisons.TryNumeric(input, new(other, op, value), out _));
            Assert.False(LinearPatternComparisons.TryNumeric(input, new(input, op, new BoundDefaultValueExpression(other)), out _));
            Assert.False(LinearPatternComparisons.TryNumeric(input, new(input, op, new BoundEmptyCollectionExpression()), out _));
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void EqualityRequiresOneMatchingContract(bool text)
    {
        var owner = Primitive(text ? SpecialType.System_String : SpecialType.System_Object);
        var capabilities = new EmissionCapabilities([], [], [EmissionDeclarationKind.ReferenceObjectOverride]);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), capabilities);
        var members = new LinearBodyMembers(Make<MethodSymbol>(SymbolKind.Method, "Caller"), types);
        MethodSymbol? Resolve(params Symbol[] candidates)
        {
            Set(owner, "GetMembers", candidates.ToImmutableArray());
            return text ? LinearPatternComparisons.TextEquality(owner) : LinearPatternComparisons.ObjectEquality(owner, members);
        }

        var valid = Equality(owner, text, RefKind.None);
        var unrelated = Equality(owner, text, RefKind.Ref);
        Assert.Null(Resolve());
        Assert.Null(Resolve(unrelated));
        Assert.Same(valid, Resolve(unrelated, valid));
        Assert.Null(Resolve(valid, unrelated, Equality(owner, text, RefKind.None)));
    }

    private static MethodSymbol Equality(NamedTypeSymbol owner, bool text, RefKind refKind)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, text ? "op_Equality" : "Equals");
        Set(method, "get_ContainingType", owner);
        Set(method, "get_IsStatic", text);
        Set(method, "get_IsVirtual", !text);
        Set(method, "get_IsAbstract", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_Arity", 0);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_ReturnType", Primitive(SpecialType.System_Boolean));
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "other");
        Set(parameter, "get_RefKind", refKind);
        Set(parameter, "get_Type", owner);
        Set(method, "get_Parameters", text ? ImmutableArray.Create(parameter, parameter) : ImmutableArray.Create(parameter));
        return method;
    }

    private static NamedTypeSymbol Primitive(SpecialType type)
    {
        var symbol = Named("Core", type.ToString());
        Set(symbol, "get_SpecialType", type);
        Set(symbol, "get_IsNullable", false);
        return symbol;
    }
}
