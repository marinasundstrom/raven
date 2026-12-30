using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearPatternsTests
{
    private struct Emitter(bool accept) : LinearPatternEmitter
    {
        public NamedTypeSymbol? PatternCollection(NamedTypeSymbol type, bool keyed) => null;

        public bool UseGraphemeChar => false;

        public int Count { get; private set; }

        public BoundExpression? First { get; private set; }

        public BoundExpression? Last { get; private set; }

        public BoundDesignator? Binding { get; private set; }

        public NamedTypeSymbol PatternType(SpecialType specialType) => throw new InvalidOperationException();

        public bool EmitCandidate(BoundExpression expression)
        {
            Count++;
            First ??= expression;
            Last = expression;
            return accept;
        }

        public bool BindPattern(BoundDesignator designator, TypeSymbol input, SyntaxNode syntax)
        {
            Binding = designator;
            return accept;
        }

        public bool RejectPattern(string detail, SyntaxNode syntax) => throw new InvalidOperationException(detail);
    }

    private static NamedTypeSymbol Integer()
    {
        var type = Named("Core", "System.Int32");
        Set(type, "get_SpecialType", SpecialType.System_Int32);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsReferenceType", false);
        Set(type, "get_IsValueType", true);
        return type;
    }

    private static LinearPatterns Patterns()
    {
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], []);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var members = new LinearBodyMembers(Make<MethodSymbol>(SymbolKind.Method, "Read"), types);
        return new(types, members, new LinearBodyLocals(), new LinearBodyBuilder(target));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NegatedConjunctionVisitsCandidatesInOrderUntilLoweringFails(bool accept)
    {
        var input = Integer();
        var left = new BoundDefaultValueExpression(input);
        var right = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, input);
        var pattern = new BoundNotPattern(new BoundAndPattern(
            new BoundComparisonPattern(input, BoundComparisonPatternOperator.GreaterThan, left),
            new BoundConstantPattern(right)));
        var emitter = new Emitter(accept);
        Assert.Equal(accept, Patterns().Lower(ref emitter, input, pattern, 7, SyntaxFactory.IdentifierName("value")));
        Assert.Equal(accept ? 2 : 1, emitter.Count);
        Assert.Same(left, emitter.First);
        Assert.Same(accept ? right : left, emitter.Last);
        Assert.Null(emitter.Binding);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExactDeclarationForwardsBindingResultWithoutEvaluatingACandidate(bool accept)
    {
        var input = Integer();
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", input);
        var binding = new BoundSingleVariableDesignator(local);
        var pattern = new BoundDeclarationPattern(input, binding);
        var emitter = new Emitter(accept);
        Assert.Equal(accept, Patterns().Lower(ref emitter, input, pattern, 7, SyntaxFactory.IdentifierName("value")));
        Assert.Same(binding, emitter.Binding);
        Assert.Equal(0, emitter.Count);
    }
}
