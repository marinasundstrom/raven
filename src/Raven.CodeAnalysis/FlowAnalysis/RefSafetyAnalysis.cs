using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal sealed class RefSafetyAnalysis : BoundTreeWalker
{
    private readonly Dictionary<LocalSymbol, Origins> _locals = new(SymbolEqualityComparer.Default);
    private readonly List<BoundExpression> _stackEscapes = [];
    private readonly List<BoundExpression> _referenceEscapes = [];
    private readonly List<RefSafetyViolation> _scopedEscapes = [];

    private readonly record struct Origins(bool Stack, bool LocalReference, Symbol? Scoped)
    {
        public Origins Combine(Origins other) =>
            new(Stack || other.Stack, LocalReference || other.LocalReference, Scoped ?? other.Scoped);
    }

    public static RefSafetyAnalysisResult Analyze(BoundNode body, bool expressionResultEscapes = false)
    {
        var analysis = new RefSafetyAnalysis();
        analysis.Visit(body);
        if (expressionResultEscapes && TryGetResultExpression(body) is { } expression)
            analysis.CheckReturn(expression);

        return analysis.ToResult();
    }

    private RefSafetyAnalysisResult ToResult()
    {
        var violations = ImmutableArray.CreateBuilder<RefSafetyViolation>(
            _stackEscapes.Count + _referenceEscapes.Count + _scopedEscapes.Count);
        foreach (var expression in _stackEscapes)
            violations.Add(new RefSafetyViolation(RefSafetyViolationKind.StackAllocationEscape, expression));
        foreach (var expression in _referenceEscapes)
            violations.Add(new RefSafetyViolation(RefSafetyViolationKind.LocalReferenceEscape, expression));
        violations.AddRange(_scopedEscapes);
        return new RefSafetyAnalysisResult(violations.MoveToImmutable());
    }

    public override void VisitVariableDeclarator(BoundVariableDeclarator node)
    {
        base.VisitVariableDeclarator(node);
        if (node.Initializer is { } initializer)
            Track(node.Local, GetOrigins(initializer));
    }

    public override void VisitLocalAssignmentExpression(BoundLocalAssignmentExpression node)
    {
        base.VisitLocalAssignmentExpression(node);
        Track(node.Local, GetOrigins(node.Right));
    }

    private void Track(LocalSymbol local, Origins origins)
    {
        if (origins.Stack || origins.LocalReference || origins.Scoped is not null)
            _locals[local] = origins.Combine(_locals.GetValueOrDefault(local));
    }

    public override void VisitParameterAssignmentExpression(BoundParameterAssignmentExpression node)
    {
        base.VisitParameterAssignmentExpression(node);
        if (node.Parameter.RefKind != RefKind.None)
            CheckReferenceWrite(node.Right);
    }

    public override void VisitByRefAssignmentExpression(BoundByRefAssignmentExpression node)
    {
        base.VisitByRefAssignmentExpression(node);
        CheckReferenceWrite(node.Right);
    }

    // Ordinary value copies through a reference do not carry the scoped lifetime.
    private void CheckReferenceWrite(BoundExpression value)
    {
        if (value.Type is { } type && SemanticFacts.MayBeRefLike(type) && GetOrigins(value).Scoped is { } origin)
            AddScopedEscape(value, origin);
    }

    public override void VisitFieldAssignmentExpression(BoundFieldAssignmentExpression node)
    {
        base.VisitFieldAssignmentExpression(node);
        if (node.Receiver is not { } receiver)
            return;

        var target = Unwrap(receiver);
        var refLike = SemanticFacts.MayBeRefLike(node.Field.Type);
        var local = target switch
        {
            BoundLocalAccess access => access.Local,
            BoundVariableExpression variable => variable.Variable,
            _ => null
        };
        if (local is not null)
        {
            var refersToLocal = node.Field.RefKind != RefKind.None &&
                Unwrap(node.Right) is BoundAddressOfExpression { Storage: BoundLocalAccess or BoundVariableExpression };
            var value = refLike ? GetOrigins(node.Right) : default;
            Track(local, new Origins(value.Stack, refersToLocal, value.Scoped));
        }
        else if (refLike && (receiver is BoundSelfExpression ||
            target is BoundParameterAccess { Parameter.RefKind: not RefKind.None }) &&
            GetOrigins(node.Right).Scoped is { } origin)
        {
            AddScopedEscape(node.Right, origin);
        }
    }

    public override void VisitReturnStatement(BoundReturnStatement node)
    {
        base.VisitReturnStatement(node);
        if (node.Expression is { } expression)
            CheckReturn(expression);
    }

    public override void VisitReturnExpression(BoundReturnExpression node)
    {
        base.VisitReturnExpression(node);
        if (node.Expression is { } expression)
            CheckReturn(expression);
    }

    public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    public override void VisitFunctionStatement(BoundFunctionStatement node) { }

    private void CheckReturn(BoundExpression expression)
    {
        var origins = GetOrigins(expression);
        if (origins.Stack && !_stackEscapes.Contains(expression))
            _stackEscapes.Add(expression);
        if (origins.LocalReference && !_referenceEscapes.Contains(expression))
            _referenceEscapes.Add(expression);
        if (origins.Scoped is { } origin && expression.Type is { } type && SemanticFacts.MayBeRefLike(type))
            AddScopedEscape(expression, origin);
    }

    private void AddScopedEscape(BoundExpression expression, Symbol origin)
    {
        foreach (var item in _scopedEscapes)
        {
            if (ReferenceEquals(item.Expression, expression) && SymbolEqualityComparer.Default.Equals(item.Origin, origin))
                return;
        }

        _scopedEscapes.Add(new RefSafetyViolation(RefSafetyViolationKind.ScopedValueEscape, expression, origin));
    }

    private static BoundExpression Unwrap(BoundExpression expression) => expression switch
    {
        BoundRequiredResultExpression required => Unwrap(required.Operand),
        BoundConversionExpression conversion => Unwrap(conversion.Expression),
        BoundParenthesizedExpression parenthesized => Unwrap(parenthesized.Expression),
        _ => expression
    };

    private Origins GetOrigins(BoundExpression expression)
    {
        switch (Unwrap(expression))
        {
            case BoundStackAllocExpression:
                return new Origins(true, false, null);
            case BoundParameterAccess parameter when parameter.Parameter.ScopedKind != ScopedKind.None:
                return new Origins(false, false, parameter.Parameter);
            case BoundLocalAccess access:
                return GetLocalOrigins(access.Local);
            case BoundVariableExpression variable:
                return GetLocalOrigins(variable.Variable);
            case BoundIfExpression conditional:
                var first = GetOrigins(conditional.ThenBranch);
                return conditional.ElseBranch is { } alternative ? first.Combine(GetOrigins(alternative)) : first;
            case BoundMatchExpression match:
                var origins = default(Origins);
                foreach (var arm in match.Arms)
                    origins = origins.Combine(GetOrigins(arm.Expression));
                return origins;
            case BoundBlockExpression block when TryGetResultExpression(block) is { } result:
                return GetOrigins(result);
            case BoundInvocationExpression invocation when invocation.Type is { } type && SemanticFacts.MayBeRefLike(type):
                return GetInvocationOrigins(invocation);
            default:
                return default;
        }
    }

    private Origins GetLocalOrigins(LocalSymbol local)
    {
        var value = _locals.GetValueOrDefault(local);
        return local.ScopedKind == ScopedKind.None ? value : new Origins(value.Stack, value.LocalReference, local);
    }

    // A ref-like result can retain its receiver or any unscoped argument.
    private Origins GetInvocationOrigins(BoundInvocationExpression invocation)
    {
        var result = invocation.Receiver is { } receiver ? GetOrigins(receiver) : default;
        if (invocation.ExtensionReceiver is { } extension && !ReferenceEquals(extension, invocation.Receiver))
            result = result.Combine(GetOrigins(extension));

        var parameters = invocation.Method.Parameters;
        var index = 0;
        foreach (var argument in invocation.Arguments)
        {
            if (index >= parameters.Length)
                break;
            if (parameters[index].ScopedKind == ScopedKind.None)
                result = result.Combine(GetOrigins(argument));
            index++;
        }

        return result;
    }

    private static BoundExpression? TryGetResultExpression(BoundNode node) => node switch
    {
        BoundBlockStatement block => (block.Statements.LastOrDefault() as BoundExpressionStatement)?.Expression,
        BoundBlockExpression block => (block.Statements.LastOrDefault() as BoundExpressionStatement)?.Expression,
        BoundExpression expression => expression,
        _ => null
    };
}
