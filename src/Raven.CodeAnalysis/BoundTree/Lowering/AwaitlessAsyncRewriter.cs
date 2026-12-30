using System.Collections.Immutable;
using System.Threading.Tasks;

namespace Raven.CodeAnalysis;

internal interface AwaitlessAsyncServices : AsyncReturnTypeServices, TypeInferenceServices
{
}

internal sealed class AwaitlessAsyncRewriter(
    AwaitlessAsyncServices services,
    TypeSymbol returnType,
    TypeSymbol resultType,
    NamedTypeSymbol taskType,
    bool generic,
    BoundExpression? completedTask) : BoundTreeRewriter
{
    private MethodSymbol? _resultFactory;

    internal static BoundBlockStatement RewriteBlock(AwaitlessAsyncServices services, TypeSymbol returnType, BoundBlockStatement body)
    {
        var rewriter = Create(services, returnType);
        return rewriter is null ? body : rewriter.RewriteBlock(body);
    }

    internal static BoundExpression RewriteLambdaBody(AwaitlessAsyncServices services, TypeSymbol returnType, BoundExpression body)
    {
        var rewriter = Create(services, returnType);
        if (rewriter is null)
            return body;

        var rewritten = rewriter.VisitExpression(body) ?? body;
        // Block returns are already wrapped. Wrapping the block adds a spurious fallback path.
        return rewritten is BoundBlockExpression ? rewritten : rewriter.RewriteReturn(rewritten);
    }

    private static AwaitlessAsyncRewriter? Create(AwaitlessAsyncServices services, TypeSymbol returnType)
    {
        var task = services.GetSpecialType(SpecialType.System_Threading_Tasks_Task);
        if (task.TypeKind == TypeKind.Error ||
            AsyncReturnTypeUtilities.ExtractAsyncResultType(services, returnType) is not { } result)
            return null;

        if (SymbolEqualityComparer.Default.Equals(returnType, task))
            return new(services, returnType, result, task, false, FindCompletedTask(task));

        if (AsyncReturnTypeUtilities.IsNonGenericValueTask(returnType))
            return new(services, returnType, result, task, false, new BoundDefaultValueExpression(returnType));

        if (returnType is NamedTypeSymbol named &&
            (AsyncReturnTypeUtilities.IsGenericValueTask(named) ||
             SymbolEqualityComparer.Default.Equals(named.OriginalDefinition, services.GetSpecialType(SpecialType.System_Threading_Tasks_Task_T))))
            return new(services, returnType, result, task, true, null);

        return null;
    }

    // Nested functions have their own return type and async policy.
    public override BoundNode VisitFunctionExpression(BoundFunctionExpression node) => node;
    public override BoundNode VisitFunctionStatement(BoundFunctionStatement node) => node;

    public override BoundNode VisitReturnStatement(BoundReturnStatement node) =>
        node.Update(RewriteReturn(VisitExpression(node.Expression)), node.ExpressionSyntax);

    public override BoundNode VisitBlockStatement(BoundBlockStatement node) => RewriteBlock(node);

    private BoundBlockStatement RewriteBlock(BoundBlockStatement node) =>
        node.Update(RewriteStatements(node.Statements), node.LocalsToDispose, node.IntroduceILScope);

    public override BoundNode VisitBlockExpression(BoundBlockExpression node) =>
        node.Update(RewriteStatements(node.Statements), node.UnitType, node.LocalsToDispose, node.IntroduceILScope);

    private IEnumerable<BoundStatement> RewriteStatements(IEnumerable<BoundStatement> original)
    {
        var statements = original.ToImmutableArray();
        ImmutableArray<BoundStatement>.Builder? changes = null;
        for (var i = 0; i < statements.Length; i++)
        {
            var rewritten = VisitStatement(statements[i]);
            if (!ReferenceEquals(statements[i], rewritten))
                (changes ??= statements.ToBuilder())[i] = rewritten;
        }
        return changes is null ? original : changes.MoveToImmutable();
    }

    private BoundExpression RewriteReturn(BoundExpression? expression)
    {
        if (expression is not null)
        {
            var conversion = services.ClassifyConversion(expression.Type ?? services.ErrorTypeSymbol, returnType, includeUserDefined: true);
            if (conversion.Exists && conversion.IsImplicit)
                return conversion.IsIdentity ? expression : new BoundConversionExpression(expression, returnType, conversion);
        }

        if (!generic && completedTask is not null)
        {
            if (expression is null || AsyncCompletionLowering.IsEmpty(expression, acceptsResult: false))
                return completedTask;

            return new BoundBlockExpression([new BoundExpressionStatement(expression), new BoundExpressionStatement(completedTask)],
                services.GetSpecialType(SpecialType.System_Unit));
        }

        if (generic && (expression ?? AsyncCompletionLowering.DefaultValue(resultType)) is { } value)
        {
            _resultFactory ??= FindResultFactory();
            if (_resultFactory is { } factory)
            {
                var target = factory.Parameters[0].Type;
                var conversion = services.ClassifyConversion(value.Type ?? services.ErrorTypeSymbol, target, includeUserDefined: true);
                var argument = conversion.Exists && !conversion.IsIdentity ? new BoundConversionExpression(value, target, conversion) : value;
                return factory.MethodKind == MethodKind.Constructor
                    ? new BoundObjectCreationExpression(factory, [argument])
                    : new BoundInvocationExpression(factory, [argument]);
            }
        }

        return expression ?? new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, returnType);
    }

    private MethodSymbol? FindResultFactory()
    {
        if (returnType is NamedTypeSymbol named && AsyncReturnTypeUtilities.IsGenericValueTask(named))
        {
            foreach (var constructor in named.Constructors)
            {
                if (!constructor.IsStatic && constructor.Parameters is [var parameter] &&
                    SymbolEqualityComparer.Default.Equals(parameter.Type, resultType))
                    return constructor;
            }
            return null;
        }

        foreach (var member in taskType.GetMembers(nameof(Task.FromResult)))
        {
            if (member is MethodSymbol { IsStatic: true, TypeParameters.Length: 1, Parameters.Length: 1 } method)
                return method.Construct(resultType);
        }
        return null;
    }

    private static BoundExpression? FindCompletedTask(NamedTypeSymbol task)
    {
        foreach (var member in task.GetMembers(nameof(Task.CompletedTask)))
        {
            if (member is PropertySymbol or FieldSymbol && member.IsStatic &&
                SymbolEqualityComparer.Default.Equals(member.UnwrapType(), task))
                return new BoundMemberAccessExpression(null, member);
        }
        return null;
    }
}
