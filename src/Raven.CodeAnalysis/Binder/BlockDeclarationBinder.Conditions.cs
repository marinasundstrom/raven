using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected SyntaxKind _ambientPatternDeclarationBindingKeyword;
    protected readonly HashSet<Symbol> _isNotNullNarrowedSymbols = new(SymbolEqualityComparer.Default);

    protected abstract bool EnableIsNotNullNarrowing { get; }
    protected abstract bool HasBranchErrors(BoundExpression expression);
    protected abstract BoundExpression BindBooleanCondition(BoundExpression condition, SyntaxNode syntax);
    public abstract BoundPattern BindPattern(PatternSyntax syntax, TypeSymbol? inputType = null);

    protected BoundStatement BindIfStatement(IfStatementSyntax syntax)
    {
        var test = BindExpression(syntax.Condition);
        var condition = BindBooleanCondition(test, syntax.Condition);
        var narrowed = EnableIsNotNullNarrowing ? DirectNotNullSymbol(condition) : null;
        var thenNode = BindThen(test, syntax.ThenStatement, narrowed);
        return FinishIf(condition, thenNode, syntax.ElseClause, syntax, syntax.IfKeyword);
    }

    private BoundStatement BindThen(BoundExpression test, StatementSyntax body, Symbol? narrowed)
    {
        var added = narrowed is not null && _isNotNullNarrowedSymbols.Add(narrowed);
        try
        {
            return test is BoundIsPatternExpression pattern
                ? BindPatternBody(pattern.Pattern, body)
                : BindStatement(body);
        }
        finally
        {
            if (added)
                _isNotNullNarrowedSymbols.Remove(narrowed!);
        }
    }

    protected BoundStatement BindIfPatternStatement(IfPatternStatementSyntax syntax)
    {
        var (condition, body) = BindPatternBranch(syntax.BindingKeyword, syntax.Pattern, syntax.Expression, syntax.ThenStatement, isLoop: false);
        return FinishIf(condition, body, syntax.ElseClause, syntax, syntax.IfKeyword);
    }

    private BoundStatement FinishIf(BoundExpression condition, BoundStatement thenNode,
        ElseClauseSyntax? elseClause, StatementSyntax syntax, SyntaxToken keyword)
    {
        var elseNode = elseClause is null ? null : BindStatement(elseClause.Statement);
        if (elseNode is not null && _containingSymbol is MethodSymbol method &&
            GetReturnTargetType(method).SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit) &&
            !IsIfStatementImplicitReturn(syntax) &&
            ProducesIgnoredValue(thenNode) && ProducesIgnoredValue(elseNode))
        {
            _diagnostics.ReportIfStatementValueIgnored(keyword.GetLocation());
        }
        return new BoundIfStatement(condition, thenNode, elseNode);
    }

    protected BoundStatement BindWhileStatement(WhileStatementSyntax syntax)
    {
        var condition = BindBooleanCondition(BindExpression(syntax.Condition), syntax.Condition);
        return new BoundWhileStatement(condition, BindLoopBody(syntax.Statement));
    }

    protected BoundStatement BindWhilePatternStatement(WhilePatternStatementSyntax syntax)
    {
        var (condition, body) = BindPatternBranch(syntax.BindingKeyword, syntax.Pattern, syntax.Expression, syntax.Statement, isLoop: true);
        return new BoundWhileStatement(condition, body);
    }

    private (BoundExpression Condition, BoundStatement Body) BindPatternBranch(SyntaxToken keyword,
        PatternSyntax pattern, ExpressionSyntax expression, StatementSyntax body, bool isLoop)
    {
        // The subject can declare out locals in the surrounding block.
        // Only the pattern and its successful body share the nested scope.
        var subject = BindExpression(expression);
        var scope = EnterBlockScope();
        try
        {
            var test = BindPatternCondition(keyword, pattern, subject);
            var condition = isLoop ? test : BindBooleanCondition(test, expression);
            RegisterConditionLocals(test.Pattern);
            return (condition, isLoop ? BindLoopBody(body) : BindStatement(body));
        }
        finally
        {
            ExitBlockScope(scope);
        }
    }

    protected BoundStatement BindLoopStatement(LoopStatementSyntax syntax)
        => new BoundLoopStatement(BindLoopBody(syntax.Statement));

    private BoundStatement BindPatternBody(BoundPattern pattern, StatementSyntax body)
    {
        var scope = EnterBlockScope();
        try
        {
            RegisterConditionLocals(pattern);
            return BindStatement(body);
        }
        finally
        {
            ExitBlockScope(scope);
        }
    }

    protected void RegisterConditionLocals(BoundPattern pattern)
    {
        foreach (var designator in pattern.GetDesignators())
        {
            if (designator is BoundSingleVariableDesignator single)
                RegisterLocalForCurrentLookup(single.Local.Name, single.Local);
        }
    }

    protected LocalSymbol GetOrCreatePatternLocal(SyntaxNode syntax, string name, bool isMutable, TypeSymbol type)
    {
        if (TryGetDeclaredLocal(syntax, out var declared))
        {
            RegisterLocalForCurrentLookup(name, declared);
            return declared;
        }

        if (_locals.TryGetValue(name, out var existing))
        {
            if (existing.Depth == _scopeDepth &&
                existing.Symbol.DeclaringSyntaxReferences.FirstOrDefault()?.GetSyntax().Parent == syntax.Parent)
            {
                _diagnostics.ReportVariableAlreadyDefined(name, syntax.GetLocation());
                return existing.Symbol;
            }
            _diagnostics.ReportVariableShadowsPreviousDeclaration(name, syntax.GetLocation());
        }
        return CreateLocalSymbol(syntax, name, isMutable, type);
    }

    private static Symbol? DirectNotNullSymbol(BoundExpression condition)
    {
        if (condition is not BoundIsPatternExpression { Pattern: BoundNotPattern { Pattern: BoundConstantPattern { ConstantValue: null } } } test)
            return null;
        return test.Expression switch
        {
            BoundLocalAccess { Local.IsMutable: false } access => access.Local,
            BoundParameterAccess access => access.Parameter,
            _ => null
        };
    }

    protected BoundExpression BindIfPatternCondition(IfPatternExpressionSyntax syntax)
        => BindPatternCondition(syntax.BindingKeyword, syntax.Pattern, BindExpression(syntax.Value));

    private BoundIsPatternExpression BindPatternCondition(
        SyntaxToken bindingKeyword,
        PatternSyntax patternSyntax,
        BoundExpression expression)
    {
        CheckPatternBindingKeyword(bindingKeyword, patternSyntax);
        return BindPatternTest(bindingKeyword, patternSyntax, expression);
    }

    protected void CheckPatternBindingKeyword(SyntaxToken bindingKeyword, PatternSyntax patternSyntax)
    {
        var inlineBindingKeyword = FindFirstInlinePatternBindingKeyword(patternSyntax);
        if (inlineBindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
        {
            _diagnostics.ReportPatternDeclarationBindingKeywordConflict(
                bindingKeyword.Text,
                inlineBindingKeyword.Text,
                inlineBindingKeyword.GetLocation());
        }
    }

    protected BoundIsPatternExpression BindPatternTest(SyntaxToken bindingKeyword, PatternSyntax patternSyntax, BoundExpression expression)
    {
        var pattern = BindHeaderPattern(bindingKeyword.Kind, patternSyntax, expression.Type);
        var booleanType = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Boolean);
        return new BoundIsPatternExpression(expression, pattern, booleanType);
    }

    protected BoundPattern BindHeaderPattern(SyntaxKind keyword, PatternSyntax syntax, TypeSymbol? inputType)
    {
        var previousBindingKeyword = _ambientPatternDeclarationBindingKeyword;
        _ambientPatternDeclarationBindingKeyword = keyword;
        try
        {
            return BindPattern(syntax, inputType);
        }
        finally
        {
            _ambientPatternDeclarationBindingKeyword = previousBindingKeyword;
        }
    }

    protected static SyntaxToken FindFirstInlinePatternBindingKeyword(PatternSyntax pattern)
    {
        // Variable patterns take precedence over individual designations.
        SyntaxToken fallback = default;
        foreach (var node in pattern.DescendantNodesAndSelf())
        {
            if (node is VariablePatternSyntax variable && BlockDeclarationSyntax.IsDeclarationBindingKeyword(variable.BindingKeyword.Kind))
                return variable.BindingKeyword;
            if (fallback.Kind == SyntaxKind.None && node is SingleVariableDesignationSyntax single &&
                BlockDeclarationSyntax.IsDeclarationBindingKeyword(single.BindingKeyword.Kind))
                fallback = single.BindingKeyword;
        }
        return fallback;
    }

    private static bool IsIfStatementImplicitReturn(StatementSyntax syntax)
    {
        if (syntax.Parent?.Parent is not (BaseMethodDeclarationSyntax or FunctionStatementSyntax or AccessorDeclarationSyntax or FunctionExpressionSyntax))
            return false;
        var statements = syntax.Parent switch
        {
            BlockStatementSyntax body => body.Statements,
            BlockSyntax block => block.Statements,
            _ => default
        };
        return statements.Count > 0 && statements[^1].Span == syntax.Span;
    }

    protected bool ProducesIgnoredValue(BoundStatement statement)
    {
        while (statement is BoundBlockStatement block && block.Statements.Count() == 1)
            statement = block.Statements.First();

        return statement is BoundExpressionStatement { Expression: var expression } && !HasBranchErrors(expression) &&
            expression.Type is { SpecialType: not SpecialType.System_Void and not SpecialType.System_Unit };
    }
}
