using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract bool HasLockMethods { get; }
    protected abstract TypeSymbol? GetTargetType(SyntaxNode node);
    protected abstract BoundExpression BindExpressionWithTargetType(ExpressionSyntax syntax, TypeSymbol? targetType,
        bool allowReturn = true, bool allowReturnInBlockExpressionsOnly = false);
    protected abstract BoundExpression ApplyConversion(BoundExpression expression, TypeSymbol targetType,
        Conversion conversion, SyntaxNode? syntax = null);

    protected BoundStatement BindLockStatement(LockStatementSyntax lockStmt)
    {
        var expression = BindExpression(lockStmt.Expression);
        var body = BindStatement(lockStmt.Statement);

        if (expression.Type is { TypeKind: not TypeKind.Error } type && !type.IsReferenceType)
        {
            _diagnostics.ReportLockExpressionMustBeReferenceType(
                type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                lockStmt.Expression.GetLocation());
        }
        else if (expression.Type is { IsReferenceType: true, TypeKind: not TypeKind.Error } && !HasLockMethods)
        {
            _diagnostics.Report(Targets.TargetDiagnostics.UnsupportedLock(lockStmt.LockKeyword.GetLocation()));
        }

        return new BoundLockStatement(expression, body);
    }

    protected BoundStatement BindTryStatement(TryStatementSyntax syntax)
    {
        var body = BindBlockStatement(syntax.Block);
        var clauses = syntax.CatchClauses;
        ImmutableArray<BoundCatchClause> handlers = [];
        if (clauses.Count > 0)
        {
            var exceptionBase = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Exception);
            var builder = ImmutableArray.CreateBuilder<BoundCatchClause>(clauses.Count);
            foreach (var clause in clauses)
                builder.Add(BindCatchClause(clause, exceptionBase));
            handlers = builder.MoveToImmutable();
        }

        var cleanup = syntax.FinallyClause is { } finallyClause ? BindBlockStatement(finallyClause.Block) : null;
        if (_containingSymbol is MethodSymbol method &&
            GetReturnTargetType(method).SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit) &&
            ProducesIgnoredValue(body) && AllHandlersProduceValues(handlers))
            _diagnostics.ReportTryStatementValueIgnored(syntax.TryKeyword.GetLocation());

        if (handlers.IsEmpty && cleanup is null)
            return body;
        return new BoundTryStatement(body, handlers, cleanup);
    }

    private bool AllHandlersProduceValues(ImmutableArray<BoundCatchClause> handlers)
    {
        foreach (var handler in handlers)
        {
            if (!ProducesIgnoredValue(handler.Block))
                return false;
        }
        return true;
    }

    private BoundCatchClause BindCatchClause(CatchClauseSyntax clause, TypeSymbol exceptionBase)
    {
        var scope = clause.Pattern is null && clause.WhenClause is null ? null : EnterBlockScope();
        try
        {
            var exceptionType = exceptionBase;
            LocalSymbol? local = null;
            BoundPattern? pattern = null;
            if (clause.Pattern is { } syntax)
            {
                pattern = BindHeaderPattern(SyntaxKind.None, syntax, exceptionBase);
                RegisterConditionLocals(pattern);
                if (syntax is DeclarationPatternSyntax declaration && pattern is BoundDeclarationPattern typed)
                {
                    exceptionType = typed.DeclaredType;
                    if (exceptionBase.TypeKind != TypeKind.Error && exceptionType.TypeKind != TypeKind.Error &&
                        !SymbolEqualityComparer.Default.Equals(exceptionBase, exceptionType) &&
                        !SemanticFacts.IsDerivedFrom(exceptionType, exceptionBase))
                    {
                        _diagnostics.ReportCatchTypeMustDeriveFromSystemException(
                            exceptionType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                            declaration.Type.GetLocation());
                    }
                    if (typed.Designator is BoundSingleVariableDesignator single)
                        local = single.Local;
                }
                else if (pattern is not BoundDiscardPattern)
                {
                    _diagnostics.ReportCatchPatternMustBeTypePattern(syntax.Kind.ToString(), clause.GetLocation());
                }
            }

            BoundExpression? guard = null;
            if (clause.WhenClause?.Guard is ExpressionSyntax filter)
            {
                var boolean = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Boolean);
                guard = BindBooleanCondition(BindExpressionWithTargetType(filter, boolean), filter);
            }
            return new BoundCatchClause(exceptionType, local, pattern, guard, BindBlockStatement(clause.Block));
        }
        finally
        {
            if (scope is not null)
                ExitBlockScope(scope);
        }
    }

    protected BoundStatement BindThrowStatement(ThrowStatementSyntax syntax)
    {
        var location = syntax.ThrowKeyword.GetLocation();
        if (_expressionContextDepth > 0)
            _diagnostics.ReportThrowStatementInExpression(location);

        if (syntax.Expression is { } operand)
            return new BoundThrowStatement(BindThrowValue(operand));
        if (!IsInCatchBody(syntax))
            _diagnostics.ReportRethrowOutsideCatch(location);
        return new BoundThrowStatement(null);
    }

    private static bool IsInCatchBody(ThrowStatementSyntax syntax)
    {
        for (var ancestor = syntax.Parent; ancestor is not null; ancestor = ancestor.Parent)
        {
            if (ancestor is CatchClauseSyntax clause)
                return clause.Block.Span.Contains(syntax.Span);
            if (ancestor is FunctionStatementSyntax or FunctionExpressionSyntax or BaseMethodDeclarationSyntax or
                AccessorDeclarationSyntax or FinallyClauseSyntax)
                return false;
        }
        return false;
    }

    protected BoundExpression BindThrowExpression(ThrowExpressionSyntax syntax)
    {
        var operand = BindThrowValue(syntax.Expression);
        var target = GetTargetType(syntax);
        var result = target is { TypeKind: not TypeKind.Error }
            ? target
            : ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Unit);
        return new BoundThrowExpression(operand, result);
    }

    private BoundExpression BindThrowValue(ExpressionSyntax syntax)
    {
        var expression = BindExpression(syntax);
        if (!ShouldAttemptConversion(expression) || expression.Type is not { TypeKind: not TypeKind.Error } type)
            return expression;

        var exceptionBase = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Exception);
        if (exceptionBase.TypeKind == TypeKind.Error)
            return expression;

        var conversion = BindingRuntime.ClassifyConversion(type, exceptionBase, includeUserDefined: true);
        if (conversion.Exists && conversion.IsImplicit)
            return ApplyConversion(expression, exceptionBase, conversion, syntax);

        _diagnostics.ReportThrowExpressionMustBeException(
            type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        return expression;
    }
}
