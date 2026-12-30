using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearConditionalValuesTests
{
    private struct Emitter(bool boundary, BoundExpression? stop = null, LinearBodyLocals? locals = null, LocalSymbol? payload = null) : LinearConditionalEmitter
    {
        public List<BoundNode> Visits { get; } = [];
        public BoundNode? Failure { get; private set; }

        public bool ConditionalValue(BoundExpression expression, TypeSymbol? expected, bool atBoundary)
        {
            Assert.Equal(boundary, atBoundary);
            if (locals is not null && payload is not null)
                Assert.Equal(Visits.Count == 1, locals.TryGetSlot(payload, out _));
            Visits.Add(expression);
            return expression != stop;
        }

        public bool ConditionalStatement(BoundStatement statement, bool atBoundary)
        {
            Assert.Equal(boundary, atBoundary);
            Visits.Add(statement);
            return true;
        }

        public bool ConditionalBranch(BoundExpression condition, int target, SyntaxNode syntax, bool atBoundary) =>
            ConditionalValue(condition, null, atBoundary);

        public bool RejectConditional(string detail, BoundNode node)
        {
            Failure = node;
            return false;
        }
    }

    private readonly LinearBodyLocals locals = new();
    private readonly NamedTypeSymbol text = Named("Core", "System.String");
    private readonly NamedTypeSymbol boolean = Named("Core", "System.Boolean");
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");
    private readonly LinearConditionalValues values;

    public LinearConditionalValuesTests()
    {
        Set(text, "get_SpecialType", SpecialType.System_String);
        Set(text, "get_IsReferenceType", true);
        Set(text, "get_IsNullable", false);
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(boolean, "get_IsNullable", false);
        var target = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            allowsManagedReferences: true, allowsExternalValueInstanceCalls: true, allowsCasePatterns: true);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        var members = new LinearBodyMembers(Make<MethodSymbol>(SymbolKind.Method, "Run"), types);
        values = new(types, members, locals, new LinearBodyBuilder(target));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BothCoalescingOperandsInheritTheEnclosingBoundary(bool boundary)
    {
        var left = new BoundDefaultValueExpression(text);
        var fallback = new BoundDefaultValueExpression(text);
        var emitter = new Emitter(boundary);
        Assert.True(values.Coalesce(ref emitter, new(left, fallback, text), syntax, boundary));
        Assert.Equal<BoundNode>([left, fallback], emitter.Visits);
    }

    [Fact]
    public void CoalescingReturnRejectsPendingOperandsBeforeEvaluation()
    {
        var left = new BoundDefaultValueExpression(text);
        var expression = new BoundNullCoalesceExpression(left, new BoundReturnExpression(left, text), text);
        var emitter = new Emitter(false);
        Assert.False(values.Coalesce(ref emitter, expression, syntax, false));
        Assert.Same(expression, emitter.Failure);
        Assert.Empty(emitter.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BlockReportsAnIllegalExitAtTheReturn(bool boundary)
    {
        var result = new BoundDefaultValueExpression(text);
        var exit = new BoundReturnStatement(result);
        var block = new BoundBlockExpression([exit, new BoundExpressionStatement(result)], text);
        var emitter = new Emitter(boundary);
        Assert.Equal(boundary, values.Block(ref emitter, block, boundary));
        Assert.Same(boundary ? null : exit, emitter.Failure);
        Assert.Equal<BoundNode>(boundary ? [exit, result] : [], emitter.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConditionalStopsOnFailedBranch(bool success)
    {
        var test = new BoundDefaultValueExpression(boolean);
        var first = new BoundDefaultValueExpression(text);
        var second = new BoundDefaultValueExpression(text);
        var emitter = new Emitter(true, success ? null : first);
        Assert.Equal(success, values.Choose(ref emitter, new(test, first, second), syntax, true));
        Assert.Equal<BoundNode>(success ? [test, first, second] : [test, first], emitter.Visits);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CarrierUnbindsPayloadAfterMemberEvaluation(bool success)
    {
        var carrier = Make<NamedTypeSymbol>(SymbolKind.Type, "Carrier", TypeKind.Struct);
        Set(carrier, "get_SpecialType", SpecialType.System_Int32);
        Set(carrier, "get_IsNullable", false);
        Set(carrier, "get_IsValueType", true);
        Set(carrier, "get_IsStatic", false);
        Set(carrier, "get_Arity", 0);
        Set(carrier, "get_DeclaredAccessibility", Accessibility.Public);
        Set(carrier, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(carrier, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(carrier, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        MethodSymbol Method(string name, TypeSymbol result, params ParameterSymbol[] parameters)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_ContainingType", carrier);
            Set(method, "get_ReturnType", result);
            Set(method, "get_Parameters", parameters.ToImmutableArray());
            Set(method, "get_DeclaredAccessibility", Accessibility.Public);
            Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
            foreach (var flag in new[] { "IsAbstract", "IsStatic", "IsGenericMethod", "IsAsync", "IsExtensionMethod" })
                Set(method, "get_" + flag, false);
            return method;
        }

        var output = Make<ParameterSymbol>(SymbolKind.Parameter, "present");
        Set(output, "get_Type", carrier);
        Set(output, "get_RefKind", RefKind.Out);
        Set(output, "get_HasExplicitDefaultValue", false);
        Set(output, "get_IsVarParams", false);
        var local = Make<LocalSymbol>(SymbolKind.Local, "payload");
        Set(local, "get_Type", text);
        var receiver = new BoundDefaultValueExpression(carrier);
        var present = new BoundDefaultValueExpression(carrier);
        var expression = new BoundCarrierConditionalAccessExpression(receiver, BoundCarrierKind.Optional, text, local, present, carrier,
            optionTryGetValueMethod: Method("TryGetValue", boolean, output), optionSomeValueGetter: Method("get_Value", text));
        var emitter = new Emitter(true, success ? null : present, locals, local);
        Assert.Equal(success, values.Carrier(ref emitter, expression, syntax, true));
        Assert.Equal<BoundNode>([receiver, present], emitter.Visits);
        Assert.False(locals.TryGetSlot(local, out _));
    }
}
