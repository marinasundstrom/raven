using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearConstructionTests
{
    private struct Emitter(BoundExpression? stop = null) : LinearOperandEmitter
    {
        public List<(BoundExpression Expression, TypeSymbol? Expected)> Visits { get; } = [];
        public string? Error { get; private set; }

        public SyntaxNode OperandSyntax(BoundExpression expression) => SyntaxFactory.IdentifierName("value");

        public bool OperandValue(BoundExpression expression, TypeSymbol? expected, bool atStatementBoundary)
        {
            Assert.False(atStatementBoundary);
            Visits.Add((expression, expected));
            return expression != stop;
        }

        public bool RejectOperand(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }

    }

    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");
    private readonly LinearConstruction construction;

    public LinearConstructionTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        Set(integer, "get_IsValueType", true);
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            allowsFunctionValues: true, allowsImportedFunctionValues: true);
        var source = Make<MethodSymbol>(SymbolKind.Method, "Run");
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        construction = new(types, new LinearBodyMembers(source, types), new LinearBodyBuilder(target));
    }

    [Theory]
    [InlineData(0, false)]
    [InlineData(1, false)]
    [InlineData(2, false)]
    [InlineData(2, true)]
    [InlineData(3, false)]
    public void ArgumentsAreCheckedBeforeEvaluationAndUseParameterTypes(int count, bool stop)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        var firstParameter = Make<ParameterSymbol>(SymbolKind.Parameter, "first");
        var secondParameter = Make<ParameterSymbol>(SymbolKind.Parameter, "second");
        var text = Named("Core", "System.String");
        Set(firstParameter, "get_Type", integer);
        Set(secondParameter, "get_Type", text);
        Set(method, "get_ContainingType", Named("Core", "Example.Pair"));
        Set(method, "get_Parameters", ImmutableArray.Create(firstParameter, secondParameter));
        ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");
        var first = new BoundDefaultValueExpression(integer);
        var second = new BoundDefaultValueExpression(text);
        var enumerations = 0;
        IEnumerable<BoundExpression> Arguments()
        {
            Assert.Equal(1, ++enumerations);
            yield return first;
            yield return second;
            yield return first;
        }

        var creation = new BoundObjectCreationExpression(method, Arguments().Take(count));
        var emitter = new Emitter(stop ? first : null);
        Assert.Equal(count == 2 && !stop, construction.Construct(ref emitter, creation, syntax));
        if (count != 2)
        {
            Assert.Empty(emitter.Visits);
            Assert.Equal("optional/expanded constructor arguments", emitter.Error);
            return;
        }

        Assert.Null(emitter.Error);
        Assert.Equal(stop ? 1 : 2, emitter.Visits.Count);
        Assert.Equal(((BoundExpression)first, (TypeSymbol?)integer), emitter.Visits[0]);
        if (!stop)
            Assert.Equal(((BoundExpression)second, (TypeSymbol?)text), emitter.Visits[1]);
    }

    [Fact]
    public void UnsupportedTupleIsRejectedBeforeElementEvaluation()
    {
        var tuple = Make<TupleTypeSymbol>(SymbolKind.Type, "Tuple", TypeKind.Tuple);
        var expression = new BoundTupleExpression([new BoundDefaultValueExpression(integer)], tuple);
        var emitter = new Emitter(null);
        var unavailable = new LinearConstruction(default, default, default);
        Assert.False(unavailable.Tuple(ref emitter, expression, syntax));
        Assert.Empty(emitter.Visits);
        Assert.Equal("lowered expression BoundTupleExpression", emitter.Error);
    }
}
