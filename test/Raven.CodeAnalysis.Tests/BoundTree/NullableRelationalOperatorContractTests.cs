using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class NullableRelationalOperatorContractTests
{
    [Theory]
    [InlineData(SyntaxKind.LessThanToken)]
    [InlineData(SyntaxKind.GreaterThanToken)]
    [InlineData(SyntaxKind.LessThanOrEqualsToken)]
    [InlineData(SyntaxKind.GreaterThanOrEqualsToken)]
    public void NullableRelationalLookupReturnsBooleanForMixedAndPairedOperands(SyntaxKind token)
    {
        var services = new Services();
        var integer = services.GetSpecialType(SpecialType.System_Int32);
        Set(integer, "get_IsValueType", true);
        Set(integer, "get_IsReferenceType", false);
        Set(integer, "get_IsNullable", false);
        Set(integer, "get_BaseType", null);
        Set(integer, "GetMembers", System.Collections.Immutable.ImmutableArray<Symbol>.Empty);
        var nullable = integer.GetNullableType();
        foreach (var (left, right) in new[] { (nullable, (TypeSymbol)integer), ((TypeSymbol)integer, nullable), (nullable, nullable) })
        {
            Assert.True(BoundBinaryOperator.TryLookup(services, token, left, right, out var op));
            Assert.Same(services.GetSpecialType(SpecialType.System_Boolean), op.ResultType);
            Assert.NotEqual(BinaryOperatorKind.None, op.OperatorKind & BinaryOperatorKind.Lifted);
            Assert.Same(left, op.LeftType);
            Assert.Same(right, op.RightType);
        }
    }

    private sealed class Services : BinaryOperatorServices
    {
        private readonly Dictionary<SpecialType, NamedTypeSymbol> _types = [];

        public TypeSymbol ErrorTypeSymbol => throw new InvalidOperationException("Unexpected error recovery.");
        public bool HasRuntimeSelfContract => false;

        public NamedTypeSymbol GetSpecialType(SpecialType type)
        {
            if (_types.TryGetValue(type, out var result))
                return result;
            result = Make<NamedTypeSymbol>(SymbolKind.Type, type.ToString(), TypeKind.Struct);
            Set(result, "get_SpecialType", type);
            Set(result, "get_EnumUnderlyingType", null);
            Set(result, "get_TypeArguments", System.Collections.Immutable.ImmutableArray<TypeSymbol>.Empty);
            Set(result, "get_Interfaces", System.Collections.Immutable.ImmutableArray<NamedTypeSymbol>.Empty);
            Set(result, "get_AllInterfaces", System.Collections.Immutable.ImmutableArray<NamedTypeSymbol>.Empty);
            _types.Add(type, result);
            return result;
        }

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => throw new InvalidOperationException("Unexpected conversion.");

        public TypeSymbol CreateNullableType(TypeSymbol type)
            => throw new InvalidOperationException("Unexpected nullable lifting.");

        public MethodSymbol? ProjectRuntimeSelfOperator(TypeSymbol receiver, MethodSymbol method)
            => throw new InvalidOperationException("Unexpected Self projection.");
    }
}
