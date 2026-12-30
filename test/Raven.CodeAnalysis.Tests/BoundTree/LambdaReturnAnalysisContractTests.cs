using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class LambdaReturnAnalysisContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ReportsOnlyExplicitReturnsOwnedByTheSelectedLambda(bool async)
    {
        var item = Named("Core", "Item");
        var result = Named("Core", "Task");
        Set(result, "get_IsNullable", false);
        Set(result, "get_SpecialType", SpecialType.System_Threading_Tasks_Task_T);
        Set(result, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(item));
        var target = Delegate(async ? result : item);
        var syntax = ReturnValue();
        var value = new BoundDefaultValueExpression(item);
        var nested = Lambda(new BoundBlockExpression([new BoundReturnStatement(value, ReturnValue())], item), target, false);
        var body = new BoundBlockExpression([
            new BoundReturnStatement(null),
            new BoundReturnStatement(value),
            new BoundExpressionStatement(nested),
            new BoundReturnStatement(value, syntax)
        ], item);
        var services = new Services();
        Analyze(services, Lambda(body, target, async), target);

        Assert.Equal(1, services.Checks);
        var report = Assert.Single(services.Reports);
        Assert.Same(value, report.Expression);
        Assert.Same(item, report.Target);
        Assert.Equal(syntax.Span, report.Location.SourceSpan);
        Assert.Same(syntax.SyntaxTree, report.Location.SourceTree);
    }

    [Theory]
    [InlineData(true, false, 0)]
    [InlineData(false, false, 1)]
    [InlineData(false, true, 0)]
    public void ConversionReportsRespectTreeIdentityAndAssignability(bool sameTree, bool assignable, int count)
    {
        var item = Named("Core", "Item");
        var target = Delegate(item);
        var syntax = ReturnValue();
        var body = new BoundBlockExpression([new BoundReturnStatement(new BoundDefaultValueExpression(item), syntax)], item);
        var services = new Services { Assignable = assignable };
        var location = (sameTree ? syntax : ReturnValue()).GetLocation();
        services.Diagnostics.Report(Diagnostic.Create(CompilerDiagnostics.CannotConvertFromTypeToType, location, "A", "B"));
        Analyze(services, Lambda(body, target, false), target);
        Assert.Equal(count, services.Reports.Count);
    }

    [Fact]
    public void ReturnUpdateRetainsSourceWhileReplacingTheValue()
    {
        var item = Named("Core", "Item");
        var syntax = ReturnValue();
        var original = new BoundReturnStatement(new BoundDefaultValueExpression(item), syntax);
        var replacement = new BoundDefaultValueExpression(item);
        var updated = Assert.IsType<BoundReturnStatement>(new ReplaceValue(replacement).Visit(original));
        Assert.Same(replacement, updated.Expression);
        Assert.Same(syntax, updated.ExpressionSyntax);
    }

    private sealed class ReplaceValue(BoundExpression replacement) : BoundTreeRewriter
    {
        public override BoundNode? VisitDefaultValueExpression(BoundDefaultValueExpression node) => replacement;
    }

    private static void Analyze(Services services, BoundFunctionExpression lambda, TypeSymbol target) =>
        LambdaReturnAnalysis.ReportDiagnostics(Make<AsyncReturnTypeServices>(SymbolKind.Type, "Compiler"),
            services, services.Diagnostics, lambda, target);

    private static ExpressionSyntax ReturnValue() =>
        SyntaxTree.ParseText("func f() -> int { return 1 }").GetRoot().DescendantNodes()
            .OfType<ReturnStatementSyntax>().Single().Expression!;

    private static NamedTypeSymbol Delegate(TypeSymbol result)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Callback", TypeKind.Delegate);
        var invoke = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        Set(invoke, "get_ReturnType", result);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(invoke));
        return type;
    }

    private static BoundFunctionExpression Lambda(BoundExpression body, TypeSymbol target, bool async)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Lambda");
        Set(method, "get_IsAsync", async);
        return new BoundFunctionExpression([], target, body, method, target, [], []);
    }

    private sealed class Services : LambdaReturnServices
    {
        internal DiagnosticBag Diagnostics { get; } = new();
        internal bool Assignable { get; init; }
        internal int Checks { get; private set; }
        internal List<(BoundExpression Expression, TypeSymbol Target, Location Location)> Reports { get; } = [];

        public bool RequiresDiagnostic(BoundExpression expression, TypeSymbol targetType)
        {
            Checks++;
            return !Assignable;
        }

        public void ReportConversion(BoundExpression expression, TypeSymbol targetType, Location location) =>
            Reports.Add((expression, targetType, location));
    }
}
