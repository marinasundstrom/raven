using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearBranchesTests
{
    private struct Emitter(bool accept) : LinearBranchEmitter
    {
        public int Count { get; private set; }

        public BoundExpression? Last { get; private set; }

        public bool Boundary { get; private set; }

        public int? PatternFailure { get; private set; }

        public bool BranchValue(BoundExpression expression, bool atStatementBoundary)
        {
            Count++;
            Last = expression;
            Boundary = atStatementBoundary;
            return accept;
        }

        public bool BranchPattern(BoundIsPatternExpression test, int fail, SyntaxNode syntax, bool atStatementBoundary)
        {
            PatternFailure = fail;
            return BranchValue(test, atStatementBoundary);
        }
    }

    private static LinearBranches Branches(EmissionCapabilities? target = null) =>
        new(new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target), new LinearBodyBuilder(target));

    [Theory]
    [InlineData(SyntaxKind.AmpersandAmpersandToken, true)]
    [InlineData(SyntaxKind.AmpersandAmpersandToken, false)]
    [InlineData(SyntaxKind.BarBarToken, true)]
    [InlineData(SyntaxKind.BarBarToken, false)]
    public void LogicalBranchesShareStateAndStopOnFailure(SyntaxKind token, bool jump)
    {
        var type = Named("Core", "System.Boolean");
        Set(type, "get_SpecialType", SpecialType.System_Boolean);
        Set(type, "get_EnumUnderlyingType", null);
        Set(type, "get_IsNullable", false);
        var services = Make<BinaryOperatorServices>(SymbolKind.Assembly, "Context");
        Set(services, "GetSpecialType", type);
        Set(services, "get_HasRuntimeSelfContract", false);
        Assert.True(BoundBinaryOperator.TryLookup(services, token, type, type, out var op));
        var left = new BoundDefaultValueExpression(type);
        var right = new BoundDefaultValueExpression(type);
        var condition = new BoundBinaryExpression(left, op, new BoundParenthesizedExpression(right));
        var syntax = SyntaxFactory.IdentifierName("condition");

        var emitter = new Emitter(true);
        Assert.True(Branches().Lower(ref emitter, condition, 7, jump, syntax, true));
        Assert.Equal(2, emitter.Count);
        Assert.Same(right, emitter.Last);
        Assert.True(emitter.Boundary);

        var failed = new Emitter(false);
        Assert.False(Branches().Lower(ref failed, condition, 7, jump, syntax, false));
        Assert.Equal(1, failed.Count);
        Assert.Same(left, failed.Last);
        Assert.False(failed.Boundary);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void ResourceGuardPrefersNullTestAndFallsBackToAvailablePatternOrValue(bool nullCheck, bool patterns)
    {
        var type = Named("Core", "System.String");
        Set(type, "get_SpecialType", SpecialType.System_String);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsNullable", false);
        var subject = new BoundDefaultValueExpression(type);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, type);
        var test = new BoundIsPatternExpression(subject, new BoundNotPattern(new BoundConstantPattern(literal)), Named("Core", "System.Boolean"));
        var target = new EmissionCapabilities([EmissionPrimitiveType.String],
            nullCheck ? [LinearInstructionKind.ReferenceIsNull] : [], allowsCasePatterns: patterns);
        var emitter = new Emitter(true);
        Assert.True(Branches(target).Lower(ref emitter, test, 7, false, SyntaxFactory.IdentifierName("resource"), true));
        Assert.Equal(1, emitter.Count);
        Assert.True(emitter.Boundary);
        Assert.Same(nullCheck ? subject : test, emitter.Last);
        Assert.Equal(!nullCheck && patterns ? 7 : (int?)null, emitter.PatternFailure);
    }
}
