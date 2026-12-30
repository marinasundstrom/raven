#if RAVEN_PORT
extern alias ported;
using TestedOperator = ported::Raven.CodeAnalysis.BoundBinaryOperator;
#else
using TestedOperator = Raven.CodeAnalysis.BoundBinaryOperator;
#endif
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class PointerOperatorValueTests
{
    [Theory]
    [InlineData(SyntaxKind.EqualsEqualsToken, "Equality")]
    [InlineData(SyntaxKind.NotEqualsToken, "Inequality")]
    [InlineData(SyntaxKind.LessThanToken, "LessThan")]
    [InlineData(SyntaxKind.GreaterThanToken, "GreaterThan")]
    [InlineData(SyntaxKind.LessThanOrEqualsToken, "LessThanOrEqual")]
    [InlineData(SyntaxKind.GreaterThanOrEqualsToken, "GreaterThanOrEqual")]
    public void ComparisonPreservesOperandIdentityAndUsesTheBooleanContract(SyntaxKind syntax, string expected)
    {
        var services = new Services();
        var left = MetadataSymbolFixture.Make<PointerTypeSymbol>(SymbolKind.Type, "Left", TypeKind.Pointer);
        var right = MetadataSymbolFixture.Make<PointerTypeSymbol>(SymbolKind.Type, "Right", TypeKind.Pointer);
        Assert.True(TestedOperator.TryLookup(services, syntax, left, right, out var operation));
        Assert.Equal(expected, operation.OperatorKind.ToString());
        Assert.Same(left, operation.LeftType);
        Assert.Same(right, operation.RightType);
        Assert.Same(services.Boolean, operation.ResultType);
        Assert.Null(operation.MethodSymbol);
    }

    private sealed class Services : BinaryOperatorServices
    {
        public NamedTypeSymbol Boolean { get; } = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "Boolean");
        private NamedTypeSymbol NativeInt { get; } = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, "NativeInt");
        public TypeSymbol ErrorTypeSymbol => throw new InvalidOperationException("No error type required for pointer comparison");
        public bool HasRuntimeSelfContract => false;
        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => specialType switch
        {
            SpecialType.System_Boolean => Boolean,
            SpecialType.System_IntPtr => NativeInt,
            _ => throw new InvalidOperationException(specialType.ToString())
        };
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) => throw new InvalidOperationException();
        public TypeSymbol CreateNullableType(TypeSymbol type) => throw new InvalidOperationException();
        public MethodSymbol? ProjectRuntimeSelfOperator(TypeSymbol receiver, MethodSymbol method) => throw new InvalidOperationException();
    }
}
