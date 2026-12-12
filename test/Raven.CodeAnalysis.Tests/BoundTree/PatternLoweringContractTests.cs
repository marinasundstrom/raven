using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class PatternLoweringContractTests
{
    private readonly TypeSymbol _nullType = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
    private readonly NamedTypeSymbol _value = ValueType("Value");

    private sealed class Visitor : BoundTreeRewriter
    {
        public List<BoundExpression> Visits { get; } = [];
        public BoundExpression? Replacement { get; init; }
        public TypeSymbol? BooleanType { get; init; }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is null)
                return null;

            Visits.Add(node);
            return Replacement ?? node;
        }

        public override Symbol? VisitSymbol(Symbol? symbol) => BooleanType ?? symbol;
    }

    [Fact]
    public void UnchangedLogicalPatternPreservesIdentityAndVisitsGuardLast()
    {
        var visitor = new Visitor();
        var lowering = new PatternLowering(visitor, _nullType);
        var first = new BoundDefaultValueExpression(_value);
        var second = new BoundDefaultValueExpression(_value);
        var guard = new BoundDefaultValueExpression(_value);
        var either = new BoundOrPattern(new BoundConstantPattern(first), new BoundDiscardPattern(_value));
        var input = new BoundGuardedPattern(new BoundNotPattern(either),
            new BoundAndPattern(new BoundDiscardPattern(_value), new BoundConstantPattern(second)), guard);

        Assert.Same(input, lowering.Rewrite(input, null));
        Assert.Equal([first, second, guard], visitor.Visits);
    }

    [Fact]
    public void IsExpressionUsesRewrittenInputAndBooleanSymbolWithoutMutatingSource()
    {
        var original = new BoundDefaultValueExpression(_value);
        var union = Carrier(_value);
        var replacement = new BoundDefaultValueExpression(union);
        var boolean = ValueType("Boolean");
        var visitor = new Visitor { Replacement = replacement, BooleanType = boolean };
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", _value);
        var capture = new BoundSingleVariableDesignator(local);
        var declaration = new BoundDeclarationPattern(_value, capture);
        var node = new BoundIsPatternExpression(original, declaration, _value, BoundExpressionReason.TypeMismatch);

        var result = new PatternLowering(visitor, _nullType).RewriteIs(node);

        Assert.Same(original, node.Expression);
        Assert.Same(declaration, node.Pattern);
        Assert.Same(replacement, result.Expression);
        Assert.Same(boolean, result.BooleanType);
        Assert.Equal(node.Reason, result.Reason);
        Assert.Same(capture, Assert.Single(result.Pattern.GetDesignators()));
        Assert.Same(union, result.Pattern.Type);
        Assert.Same(original, Assert.Single(visitor.Visits));
    }

    [Fact]
    public void RewritingConstantKeepsCaptureAndReason()
    {
        var original = new BoundDefaultValueExpression(_value);
        var replacement = new BoundDefaultValueExpression(_value);
        var visitor = new Visitor { Replacement = replacement };
        var capture = new BoundDiscardDesignator(_value);
        var input = new BoundConstantPattern(original, capture, BoundExpressionReason.ConstantExpected);
        var result = Assert.IsType<BoundConstantPattern>(new PatternLowering(visitor, _nullType).Rewrite(input, null));

        Assert.Same(replacement, result.Expression);
        Assert.Same(capture, result.Designator);
        Assert.Equal(input.Reason, result.Reason);
        Assert.Same(original, input.Expression);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void RangeVisitsOnlySuppliedBoundsInSourceOrder(bool hasStart, bool hasEnd)
    {
        var visitor = new Visitor();
        var start = hasStart ? new BoundDefaultValueExpression(_value) : null;
        var end = hasEnd ? new BoundDefaultValueExpression(_value) : null;
        var input = new BoundRangePattern(_value, start, end);

        var result = new PatternLowering(visitor, _nullType).Rewrite(input, _value);

        Assert.Same(_value, result.Type);
        Assert.Equal(new BoundExpression?[] { start, end }.OfType<BoundExpression>(), visitor.Visits);
    }

    [Fact]
    public void TypedEmptyPropertyAndLiteralUseTheMatchingUnionAccessor()
    {
        var union = Carrier(_value);
        var visitor = new Visitor();
        var lowering = new PatternLowering(visitor, _nullType);
        var property = new BoundPropertyPattern(union, union, _value, null, []);
        var literal = new BoundConstantPattern(new LiteralTypeSymbol(_value, 42,
            Make<AssemblySymbol>(SymbolKind.Assembly, "Lib")));

        var fromProperty = Assert.IsType<BoundUnionMemberPattern>(lowering.Rewrite(property, union));
        var fromLiteral = Assert.IsType<BoundUnionMemberPattern>(lowering.Rewrite(literal, union));

        Assert.Same(_value, fromProperty.MemberType);
        Assert.Same(fromProperty.TryGetMethod, fromLiteral.TryGetMethod);
        Assert.Same(literal, fromLiteral.Pattern);
        Assert.Empty(visitor.Visits);
    }

    [Fact]
    public void NullDiscardUsesHostNullTypeAndKeepsDiagnosticReason()
    {
        var input = new BoundDeclarationPattern(_nullType, new BoundDiscardDesignator(_nullType), BoundExpressionReason.OtherError);
        var result = new PatternLowering(new Visitor(), _nullType).Rewrite(input, null);

        Assert.Same(_nullType, result.Type);
        Assert.Equal(input.Reason, result.Reason);
        Assert.Null(Assert.IsType<BoundConstantPattern>(result).ConstantValue);
    }

    [Fact]
    public void ExistingMemberUsesItsOwnInputAndDoesNotNestExtraction()
    {
        var lowering = new PatternLowering(new Visitor(), _nullType);
        var union = Carrier(_value);
        var declaration = new BoundDeclarationPattern(_value, new BoundDiscardDesignator(_value));
        var member = Assert.IsType<BoundUnionMemberPattern>(lowering.Rewrite(declaration, union));
        Assert.Same(member, lowering.Rewrite(member, union));
    }

    private static NamedTypeSymbol ValueType(string name)
    {
        var type = Named("Lib", "Example." + name);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsUnion", false);
        Set(type, "get_IsUnionCase", false);
        return type;
    }

    private static UnionSymbol Carrier(NamedTypeSymbol member)
    {
        var result = ValueType("Boolean");
        Set(result, "get_SpecialType", SpecialType.System_Boolean);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_RefKind", RefKind.Out);
        Set(parameter, "get_Type", member);
        var method = Make<MethodSymbol>(SymbolKind.Method, "TryGetValue");
        Set(method, "get_IsStatic", false);
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        var union = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        Set(union, "get_IsUnion", true);
        Set(union, "get_IsUnionCase", false);
        Set(union, "get_MemberTypes", ImmutableArray.Create<TypeSymbol>(member));
        Set(union, "GetMembers", new Func<object?[]?, object?>(args =>
            (string)args![0]! == "TryGetValue" ? ImmutableArray.Create<Symbol>(method) : ImmutableArray<Symbol>.Empty));
        return union;
    }
}
