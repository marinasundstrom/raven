using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    public ControlFlowAnalysis AnalyzeControlFlow(StatementSyntax statement)
    {
        ValidateSyntaxNode(statement, nameof(statement));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        EnsureControlFlowBindingReady(statement);

        var region = new ControlFlowRegion(statement);
        return AnalyzeControlFlowInternal(region, statement);
    }

    public ControlFlowAnalysis AnalyzeControlFlow(StatementSyntax firstStatement, StatementSyntax lastStatement)
    {
        ValidateSyntaxNode(firstStatement, nameof(firstStatement));
        ValidateSyntaxNode(lastStatement, nameof(lastStatement));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        if (!ControlFlowRegion.IsValidRange(firstStatement, lastStatement))
            return new ControlFlowAnalysis { Succeeded = false };

        var region = new ControlFlowRegion(firstStatement, lastStatement);
        EnsureControlFlowBindingReady(firstStatement.Parent!);
        var walker = new ControlFlowWalker(this, region);
        walker.AnalyzeRange(firstStatement, lastStatement);
        return walker.ToResult();
    }

    internal ControlFlowAnalysis AnalyzeControlFlowInternal(ControlFlowRegion region, StatementSyntax statement, bool analyzeJumpPoints = true)
    {
        var walker = new ControlFlowWalker(this, region, analyzeJumpPoints);
        walker.Analyze(statement);

        return walker.ToResult();
    }

    internal ControlFlowAnalysis AnalyzeControlFlowInternal(BlockSyntax block, bool analyzeJumpPoints = true)
    {
        if (block.Statements.Count == 0)
        {
            return new ControlFlowAnalysis
            {
                StartPointIsReachable = true,
                EndPointIsReachable = true,
                ReturnStatements = ImmutableArray<SyntaxNode>.Empty,
                EntryPoints = ImmutableArray<SyntaxNode>.Empty,
                ExitPoints = ImmutableArray<SyntaxNode>.Empty,
                UnreachableStatements = ImmutableArray<StatementSyntax>.Empty,
                Succeeded = true
            };
        }

        var first = block.Statements[0];
        var last = block.Statements[^1];
        var region = new ControlFlowRegion(first, last);

        var walker = new ControlFlowWalker(this, region, analyzeJumpPoints);
        walker.Analyze(block);

        return walker.ToResult();
    }
}

public sealed class ControlFlowRegion
{
    public StatementSyntax FirstStatement { get; }
    public StatementSyntax LastStatement { get; }
    public BlockStatementSyntax? EnclosingBlock => FirstStatement.Parent as BlockStatementSyntax;

    public ControlFlowRegion(StatementSyntax singleStatement)
    {
        FirstStatement = LastStatement = singleStatement;
    }

    public ControlFlowRegion(StatementSyntax first, StatementSyntax last)
    {
        if (!IsValidRange(first, last))
            throw new ArgumentException("Region statements must occur in source order in the same block.");

        FirstStatement = first;
        LastStatement = last;
    }

    internal static bool IsValidRange(StatementSyntax first, StatementSyntax last) =>
        first.Parent is BlockStatementSyntax or BlockSyntax &&
        SameNode(first.Parent, last.Parent) && first.Position <= last.Position;

    // Diagnostics and later queries can materialize separate wrappers for the same syntax.
    private static bool SameNode(SyntaxNode? left, SyntaxNode? right) =>
        ReferenceEquals(left, right) ||
        left is not null && right is not null && left.Kind == right.Kind &&
        left.SyntaxTree is { } tree && ReferenceEquals(tree, right.SyntaxTree) && left.Span == right.Span;

    // Walk only the ancestors of a queried node. Most regions never need a membership test.
    public bool Contains(SyntaxNode node) => ContainsNode(FirstStatement, LastStatement, node);

    private static bool ContainsNode(StatementSyntax first, StatementSyntax last, SyntaxNode node)
    {
        var parent = first.Parent;
        for (var current = node; current is not null; current = current.Parent)
        {
            if (!SameNode(current.Parent, parent))
                continue;

            if (ReferenceEquals(first, last))
                return SameNode(current, first);

            return current is StatementSyntax &&
                current.Position >= first.Position && current.Position <= last.Position;
        }

        return false;
    }
}

internal sealed partial class ControlFlowWalker : SyntaxWalker
{
    private readonly SemanticModel _semanticModel;
    private readonly ControlFlowRegion? _region;
    private readonly bool _analyzeJumpPoints;
    private readonly List<SyntaxNode> _returnStatements = new();
    private readonly List<StatementSyntax> _unreachableStatements = new();
    private readonly List<SyntaxNode> _entryPoints = new();
    private readonly List<SyntaxNode> _exitPoints = new();
    private HashSet<int>? _forwardTargets;
    private bool _startPointIsReachable = true;
    private bool _endPointIsReachable = true;
    private readonly Stack<LoopContext> _loopContexts = new();

    public ControlFlowWalker(SemanticModel semanticModel, ControlFlowRegion? region = null, bool analyzeJumpPoints = true)
    {
        _semanticModel = semanticModel;
        _region = region;
        _analyzeJumpPoints = analyzeJumpPoints;
    }

    public void Analyze(StatementSyntax statement)
    {
        _endPointIsReachable = AnalyzeStatement(statement, isReachable: true);
    }

    public void Analyze(BlockSyntax block)
    {
        _endPointIsReachable = AnalyzeBlockStatements(block.Statements, isReachable: true);
    }

    internal void AnalyzeRange(StatementSyntax first, StatementSyntax last)
    {
        var statements = first.Parent switch
        {
            BlockStatementSyntax block => block.Statements,
            BlockSyntax expression => expression.Statements,
            _ => throw new ArgumentException("Expected a statement range in a block.")
        };

        // The prefix determines reachability, but its transfers belong outside the range.
        var reachable = true;
        foreach (var statement in statements)
        {
            if (statement.Position == first.Position)
            {
                _returnStatements.Clear();
                _entryPoints.Clear();
                _exitPoints.Clear();
                _startPointIsReachable = reachable;
            }

            reachable = AnalyzeStatement(statement, reachable);
            if (statement.Position == last.Position)
                break;
        }

        _endPointIsReachable = reachable;
    }

    private bool AnalyzeStatement(StatementSyntax statement, bool isReachable)
    {
        // A local function declaration does not execute in the enclosing flow.
        // Its body is analyzed independently, even when declared after a return.
        if (statement is FunctionStatementSyntax)
            return isReachable;

        if (!isReachable && statement is LabeledStatementSyntax && _forwardTargets?.Contains(statement.Position) == true)
            isReachable = true;

        if (!isReachable)
        {
            MarkUnreachable(statement);
            return false;
        }

        switch (statement)
        {
            case BlockStatementSyntax block:
                return AnalyzeBlock(block, isReachable);
            case IfStatementSyntax ifStatement:
                return AnalyzeIf(ifStatement.Condition, ifStatement.ThenStatement, ifStatement.ElseClause?.Statement);
            case IfPatternStatementSyntax ifPattern:
                return AnalyzeIf(ifPattern.Expression, ifPattern.ThenStatement, ifPattern.ElseClause?.Statement);
            case WhileStatementSyntax whileStatement:
                var whileConditionReachable = AnalyzeRequiredExpression(whileStatement.Condition, isReachable);
                var whileHasReachableBreak = AnalyzeLoopBody(whileStatement, whileStatement.Statement, whileConditionReachable);
                if (!whileConditionReachable)
                {
                    return false;
                }

                return IsConstantTrue(whileStatement.Condition)
                    ? isReachable && whileHasReachableBreak
                    : isReachable;
            case WhilePatternStatementSyntax whilePatternStatement:
                var whilePatternExpressionReachable = AnalyzeRequiredExpression(whilePatternStatement.Expression, isReachable);
                AnalyzeLoopBody(whilePatternStatement, whilePatternStatement.Statement, whilePatternExpressionReachable);
                return whilePatternExpressionReachable;
            case ForStatementSyntax forStatement:
                var forExpressionReachable = AnalyzeRequiredExpression(forStatement.Expression, isReachable);
                AnalyzeLoopBody(forStatement, forStatement.Body, forExpressionReachable);
                return forExpressionReachable;
            case LoopStatementSyntax loopStatement:
                var hasReachableBreak = AnalyzeLoopBody(loopStatement, loopStatement.Statement, isReachable);
                return isReachable && hasReachableBreak;
            case MatchStatementSyntax matchStatement:
                return AnalyzeMatchStatement(matchStatement, isReachable);
            case LockStatementSyntax lockStatement:
                var lockExpressionReachable = AnalyzeRequiredExpression(lockStatement.Expression, isReachable);
                return AnalyzeStatement(lockStatement.Statement, lockExpressionReachable);
            case CheckedStatementSyntax checkedStatement:
                return AnalyzeStatement(checkedStatement.Block, isReachable);
            case UnsafeStatementSyntax unsafeStatement:
                return AnalyzeStatement(unsafeStatement.Block, isReachable);
            case TryStatementSyntax tryStatement:
                return AnalyzeTryStatement(tryStatement, isReachable);
            case UseDeclarationStatementSyntax { InBlockClause.Block: { } inBlock } useDeclaration:
                Visit(useDeclaration.Declaration);
                return AnalyzeStatement(inBlock, isReachable);
            case LabeledStatementSyntax labeledStatement:
                VisitLabeledStatement(labeledStatement);
                return AnalyzeStatement(labeledStatement.Statement, isReachable);
            case GotoStatementSyntax gotoStatement:
                VisitJump(gotoStatement, reachable: true);
                return false;
            case BreakStatementSyntax breakStatement:
                base.VisitBreakStatement(breakStatement);
                MarkReachableBreak(breakStatement.Identifier, breakStatement);
                return false;
            case ContinueStatementSyntax continueStatement:
                base.VisitContinueStatement(continueStatement);
                return false;
            case ReturnStatementSyntax returnStatement:
                VisitReturnStatement(returnStatement);
                _returnStatements.Add(returnStatement);
                return false;
            case MacroExpansionStatementSyntax { Keyword.ValueText: "expand" } expandStatement:
                Visit(expandStatement.Expression);
                _returnStatements.Add(expandStatement);
                return false;
            case ThrowStatementSyntax throwStatement:
                base.VisitThrowStatement(throwStatement);
                return false;
            case ExpressionStatementSyntax expressionStatement:
                if (expressionStatement.Expression is IfExpressionSyntax or IfPatternExpressionSyntax)
                {
                    return AnalyzeBranchExpression(expressionStatement.Expression, null, isReachable);
                }

                base.VisitExpressionStatement(expressionStatement);
                CollectReturnExpressions(expressionStatement.Expression);

                // A trailing expression can be cached under its contextual return
                // type. Its bound statement still owns the authoritative expression.
                // Do not re-enter semantic binding from a control-flow walk.
                var boundExpression = (_semanticModel.TryGetCachedBoundNode(expressionStatement) as BoundExpressionStatement)?.Expression
                    ?? _semanticModel.TryGetCachedBoundNode(expressionStatement.Expression) as BoundExpression;
                return boundExpression is null || !BoundNodeFacts.IsAbruptExpression(boundExpression);
            case LocalDeclarationStatementSyntax localDeclaration:
                base.VisitLocalDeclarationStatement(localDeclaration);
                CollectReturnExpressions(localDeclaration.Declaration);
                var boundDeclaration = _semanticModel.TryGetCachedBoundNode(localDeclaration) as BoundLocalDeclarationStatement;
                return boundDeclaration is null ||
                    !boundDeclaration.Declarators.Any(static declarator =>
                        declarator.Initializer is not null && BoundNodeFacts.IsAbruptExpression(declarator.Initializer));
            default:
                base.Visit(statement);
                return true;
        }
    }

    private bool AnalyzeIf(ExpressionSyntax condition, StatementSyntax thenStatement, StatementSyntax? elseStatement)
    {
        var before = AnalyzeRequiredExpression(condition, true);
        var thenReachable = AnalyzeStatement(thenStatement, before);
        var elseReachable = elseStatement is null ? before : AnalyzeStatement(elseStatement, before);
        return thenReachable || elseReachable;
    }

    private void CollectReturnExpressions(SyntaxNode node)
    {
        if (node is ReturnExpressionSyntax returnExpression)
            _returnStatements.Add(returnExpression);
        else if (node is MacroExpansionExpressionSyntax { Keyword.ValueText: "expand" } expandExpression)
            _returnStatements.Add(expandExpression);
        else if (node is BreakExpressionSyntax breakExpression)
            MarkReachableBreak(breakExpression.Identifier, breakExpression);

        foreach (var child in node.ChildNodes())
        {
            if (child is FunctionExpressionSyntax or FunctionStatementSyntax)
                continue;

            CollectReturnExpressions(child);
        }
    }

    private bool AnalyzeRequiredExpression(
        ExpressionSyntax expression,
        bool isReachable,
        BoundExpression? knownBoundExpression = null)
    {
        Visit(expression);
        CollectReturnExpressions(expression);

        if (!isReachable)
            return false;

        var boundExpression = knownBoundExpression ??
            _semanticModel.TryGetCachedBoundNode(expression) as BoundExpression ??
            _semanticModel.TryGetCachedBoundNode(
                expression,
                _semanticModel.Compilation.GetSpecialType(SpecialType.System_Boolean)) as BoundExpression ??
            _semanticModel.GetBoundNode(expression);
        return !BoundNodeFacts.IsAbruptExpression(boundExpression);
    }

    private bool AnalyzeBlock(BlockStatementSyntax block, bool isReachable)
        => AnalyzeBlockStatements(block.Statements, isReachable);

    private bool AnalyzeBlockStatements(IEnumerable<StatementSyntax> statements, bool isReachable)
    {
        var currentReachable = isReachable;

        foreach (var statement in statements)
            currentReachable = AnalyzeStatement(statement, currentReachable);

        return currentReachable;
    }

    private bool AnalyzeLoopBody(StatementSyntax loop, StatementSyntax body, bool isReachable)
    {
        var context = new LoopContext(loop);
        _loopContexts.Push(context);

        try
        {
            _ = AnalyzeStatement(body, isReachable);
            return context.HasReachableBreak;
        }
        finally
        {
            _loopContexts.Pop();
        }
    }

    private void MarkReachableBreak(SyntaxToken identifier, SyntaxNode transfer)
    {
        if (_loopContexts.Count == 0)
            return;

        if (identifier.IsMissing || identifier.Kind == SyntaxKind.None)
        {
            _loopContexts.Peek().HasReachableBreak = true;
            return;
        }

        var labeledLoop = transfer.Ancestors().OfType<LabeledStatementSyntax>()
            .FirstOrDefault(label => label.Identifier.ValueText == identifier.ValueText);
        if (labeledLoop is null)
            return;

        var target = UnwrapLabeledStatement(labeledLoop.Statement);
        foreach (var context in _loopContexts)
        {
            if (ReferenceEquals(context.Loop, target))
            {
                context.HasReachableBreak = true;
                return;
            }
        }
    }

    private static StatementSyntax UnwrapLabeledStatement(StatementSyntax statement)
    {
        while (statement is LabeledStatementSyntax labeled)
            statement = labeled.Statement;
        return statement;
    }

    private static bool IsConstantTrue(ExpressionSyntax expression)
        => ConstantValueEvaluator.TryEvaluate(expression, out var value) && value is true;

    private bool AnalyzeMatchStatement(MatchStatementSyntax matchStatement, bool isReachable)
    {
        if (_semanticModel.TryGetCachedBoundNode(matchStatement) is not BoundMatchStatement boundMatch ||
            boundMatch.Arms.IsDefaultOrEmpty ||
            boundMatch.Arms.Length != matchStatement.Arms.Count)
        {
            base.VisitMatchStatement(matchStatement);
            return isReachable;
        }

        var scrutineeReachable = AnalyzeRequiredExpression(matchStatement.Expression, isReachable);

        var anyArmCompletes = false;
        for (var index = 0; index < matchStatement.Arms.Count; index++)
        {
            var arm = matchStatement.Arms[index];
            Visit(arm.Pattern);
            Visit(arm.WhenClause);
            anyArmCompletes |= AnalyzeBranchExpression(
                arm.Expression,
                boundMatch.Arms[index].Expression,
                scrutineeReachable);
        }

        var evaluator = new MatchExhaustivenessEvaluator(
            _semanticModel.Compilation,
            _semanticModel.TryGetCachedBoundNode);
        var exhaustiveness = evaluator.Evaluate(matchStatement, boundMatch, default);

        return scrutineeReachable && (!exhaustiveness.IsExhaustive || anyArmCompletes);
    }

    private bool AnalyzeBranchExpression(
        ExpressionSyntax expression,
        BoundExpression? boundExpression,
        bool isReachable)
    {
        switch (expression)
        {
            case IfExpressionSyntax conditional:
                return AnalyzeConditionalBranches(conditional.Condition, conditional.Expression, conditional.ElseClause, isReachable);
            case IfPatternExpressionSyntax conditional:
                Visit(conditional.Pattern);
                return AnalyzeConditionalBranches(conditional.Value, conditional.Expression, conditional.ElseClause, isReachable);
            case BlockSyntax block:
                return AnalyzeBlockStatements(block.Statements, isReachable);
            case ReturnExpressionSyntax returnExpression:
                Visit(returnExpression.Expression);
                _returnStatements.Add(returnExpression);
                return false;
            case ThrowExpressionSyntax throwExpression:
                Visit(throwExpression.Expression);
                return false;
            case ParenthesizedExpressionSyntax parenthesized:
                return AnalyzeBranchExpression(parenthesized.Expression, boundExpression, isReachable);
            default:
                Visit(expression);
                CollectReturnExpressions(expression);
                return isReachable && !BoundNodeFacts.IsAbruptExpression(boundExpression
                    ?? _semanticModel.TryGetCachedBoundNode(expression) as BoundExpression);
        }
    }

    private bool AnalyzeConditionalBranches(
        ExpressionSyntax condition,
        ExpressionSyntax thenExpression,
        ElseExpressionClauseSyntax? elseClause,
        bool isReachable)
    {
        // Discarded branches may have synthetic unit tails in the bound tree.
        // Walk source statements so those tails cannot reopen a returning path.
        var beforeBranches = AnalyzeRequiredExpression(condition, isReachable);
        var thenReachable = AnalyzeBranchExpression(thenExpression, null, beforeBranches);
        var elseReachable = elseClause is null
            ? beforeBranches
            : AnalyzeBranchExpression(elseClause.Expression, null, beforeBranches);
        return thenReachable || elseReachable;
    }

    private bool AnalyzeTryStatement(TryStatementSyntax tryStatement, bool isReachable)
    {
        var boundTryStatement = _semanticModel.TryGetCachedBoundNode(tryStatement) as BoundTryStatement;
        List<(LoopContext Context, bool HasBreak)>? loopBreakStates = null;
        if (tryStatement.FinallyClause is not null && _loopContexts.Count > 0)
        {
            loopBreakStates = new List<(LoopContext Context, bool HasBreak)>(_loopContexts.Count);
            foreach (var context in _loopContexts)
                loopBreakStates.Add((context, context.HasReachableBreak));
        }

        var tryReachable = AnalyzeStatement(tryStatement.Block, isReachable);
        var reachesEnd = tryReachable;

        for (var index = 0; index < tryStatement.CatchClauses.Count; index++)
        {
            var catchClause = tryStatement.CatchClauses[index];
            var catchEntryReachable = isReachable;
            if (catchClause.WhenClause?.Guard is ExpressionSyntax guard)
            {
                var boundGuard = boundTryStatement is not null && index < boundTryStatement.CatchClauses.Length
                    ? boundTryStatement.CatchClauses[index].Guard
                    : null;
                catchEntryReachable = AnalyzeRequiredExpression(guard, catchEntryReachable, boundGuard);
                if (ConstantValueEvaluator.TryEvaluate(guard, out var filterValue) && filterValue is false)
                    catchEntryReachable = false;
            }

            var catchReachable = AnalyzeStatement(catchClause.Block, catchEntryReachable);
            reachesEnd |= catchReachable;
        }

        if (tryStatement.FinallyClause is { } finallyClause)
        {
            if (loopBreakStates is not null)
            {
                for (var index = 0; index < loopBreakStates.Count; index++)
                {
                    var (context, before) = loopBreakStates[index];
                    loopBreakStates[index] = (context, context.HasReachableBreak);
                    context.HasReachableBreak = before;
                }
            }

            var finallyReachesEnd = AnalyzeStatement(finallyClause.Block, isReachable);
            if (finallyReachesEnd && loopBreakStates is not null)
            {
                for (var index = 0; index < loopBreakStates.Count; index++)
                    loopBreakStates[index].Context.HasReachableBreak |= loopBreakStates[index].HasBreak;
            }
            else if (!finallyReachesEnd)
            {
                reachesEnd = false;
            }
        }

        return reachesEnd;
    }

    public override void VisitGotoStatement(GotoStatementSyntax node) => VisitJump(node, reachable: false);

    private void VisitJump(GotoStatementSyntax node, bool reachable)
    {
        var target = _analyzeJumpPoints
            ? _semanticModel.GetLabelTarget(node)
            : _semanticModel.GetRegisteredLabelTarget(node);
        if (target is not null)
        {
            if (reachable && target.Position > node.Position)
                (_forwardTargets ??= new()).Add(target.Position);

            if (_analyzeJumpPoints && _region is not null)
            {
                var inside = _region.Contains(node);
                var targetInside = _region.Contains(target);
                if (inside && !targetInside && !_exitPoints.Contains(node))
                    _exitPoints.Add(node);
                else if (!inside && targetInside && !_entryPoints.Contains(target))
                    _entryPoints.Add(target);
            }
        }

        base.VisitGotoStatement(node);
    }

    public override void VisitLabeledStatement(LabeledStatementSyntax node)
    {
        if (_analyzeJumpPoints && _region is not null && _region.Contains(node))
        {
            if (_semanticModel.HasExternalGotoToLabel(node, _region))
            {
                if (!_entryPoints.Contains(node))
                    _entryPoints.Add(node);
            }
        }

        base.VisitLabeledStatement(node);
    }

    public ControlFlowAnalysis ToResult()
    {
        return new ControlFlowAnalysis
        {
            StartPointIsReachable = _startPointIsReachable,
            EndPointIsReachable = _endPointIsReachable,
            ReturnStatements = _returnStatements.ToImmutableArray(),
            EntryPoints = _entryPoints.ToImmutableArray(),
            ExitPoints = _exitPoints.ToImmutableArray(),
            UnreachableStatements = _unreachableStatements.ToImmutableArray(),
            Succeeded = true
        };
    }

    private void MarkUnreachable(StatementSyntax statement)
    {
        if (_region is not null && !_region.Contains(statement))
            return;

        if (!_unreachableStatements.Contains(statement))
            _unreachableStatements.Add(statement);
    }

    private sealed class LoopContext(StatementSyntax loop)
    {
        public StatementSyntax Loop { get; } = loop;

        public bool HasReachableBreak { get; set; }
    }
}

public partial class SemanticModel
{
    public LabeledStatementSyntax? GetLabelTarget(GotoStatementSyntax gotoStatement)
    {
        EnsureControlFlowBindingReady(gotoStatement);
        return GetRegisteredLabelTarget(gotoStatement);
    }

    // Binding may ask for reachability before it can safely start a semantic query.
    internal LabeledStatementSyntax? GetRegisteredLabelTarget(GotoStatementSyntax gotoStatement)
    {
        return SyntaxReferenceKey.TryCreate(gotoStatement, out var key) && _gotoTargets.TryGetValue(key, out var entry)
            ? entry.Target
            : null;
    }

    public bool HasExternalGotoToLabel(LabeledStatementSyntax labeledStatement, ControlFlowRegion region)
    {
        EnsureControlFlowBindingReady(labeledStatement);

        foreach (var (jump, target) in _gotoTargets.Values)
        {
            if (ReferenceEquals(target.SyntaxTree, labeledStatement.SyntaxTree) && target.Span == labeledStatement.Span &&
                !region.Contains(jump))
                return true;
        }

        return false;
    }

    private void EnsureControlFlowBindingReady(SyntaxNode node)
    {
        EnsureBindingReadyForSemanticQuery();

        var root = GetControlFlowBindingRoot(node);
        if (root is CompilationUnitSyntax compilationUnit)
            EnsureTopLevelCompilationUnitBound(compilationUnit);
        else
            _ = TryGetBoundNodeForSemanticQuery(root, out _);
    }

    private static SyntaxNode GetControlFlowBindingRoot(SyntaxNode node)
    {
        for (var current = node; current is not null; current = current.Parent)
        {
            switch (current)
            {
                case BlockStatementSyntax or BlockSyntax:
                    return current;
                case GlobalStatementSyntax globalStatement:
                    return globalStatement.SyntaxTree.GetRoot() is CompilationUnitSyntax compilationUnit
                        ? compilationUnit
                        : globalStatement;
            }
        }

        return node;
    }
}

public sealed class ControlFlowAnalysis
{
    /// <summary>
    /// Indicates whether a region completes normally. Return true if and only if the end of the last statement in a region is reachable or the region contains no statements.
    /// </summary>
    public bool EndPointIsReachable { get; init; }

    /// <summary>
    /// The set of statements inside the region what are the destination of branches outside the region.
    /// </summary>
    public ImmutableArray<SyntaxNode> EntryPoints { get; init; }

    /// <summary>
    /// The set of statements inside a region that jump to locations outside the region.
    /// </summary>
    public ImmutableArray<SyntaxNode> ExitPoints { get; init; }

    /// <summary>
    /// The set of return statements found within a region.
    /// </summary>
    public ImmutableArray<SyntaxNode> ReturnStatements { get; init; }

    public bool StartPointIsReachable { get; init; }

    /// <summary>
    /// Returns true if and only if analysis was successful. Analysis can fail if the region does not properly span a single expression, a single statement, or a contiguous series of statements within the enclosing block
    /// </summary>
    public bool Succeeded { get; init; }

    /// <summary>
    /// Statements that were determined to be unreachable during analysis.
    /// </summary>
    public ImmutableArray<StatementSyntax> UnreachableStatements { get; init; }
}
