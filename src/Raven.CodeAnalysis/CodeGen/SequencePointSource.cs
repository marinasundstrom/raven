using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class SequencePointSource
{
    private readonly Compilation _compilation;
    private readonly SemanticModel? _primary;
    private readonly FunctionExpressionSyntax? _lambda;
    private List<SemanticModel>? _others;

    internal SequencePointSource(MethodBodyGenerator host)
    {
        _compilation = host.Compilation;
        var method = host.MethodSymbol;
        var references = method.DeclaringSyntaxReferences;
        if (references.FirstOrDefault()?.SyntaxTree is { } tree)
            _primary = _compilation.GetSemanticModel(tree);

        if (method.MethodKind == MethodKind.LambdaMethod)
            _lambda = references.Select(static r => r.GetSyntax()).OfType<FunctionExpressionSyntax>().FirstOrDefault();
    }

    internal static SyntaxNode ForEmission(SyntaxNode syntax)
    {
        return syntax switch
        {
            MethodDeclarationSyntax method => method.Body is { } methodBody && methodBody.Statements.Count > 0
                ? methodBody.Statements[0]
                : (SyntaxNode?)method.ExpressionBody?.Expression ?? method,
            FunctionStatementSyntax function => function.Body is { } functionBody && functionBody.Statements.Count > 0
                ? functionBody.Statements[0]
                : (SyntaxNode?)function.ExpressionBody?.Expression ?? function,
            CompilationUnitSyntax compilationUnit => (SyntaxNode?)MethodBodyGenerator.GetTopLevelStatements(compilationUnit).FirstOrDefault() ?? compilationUnit,
            ArrowExpressionClauseSyntax arrow => arrow.Expression,
            FunctionExpressionSyntax lambda => (SyntaxNode?)lambda.Body ?? lambda.ExpressionBody?.Expression ?? lambda,
            BlockSyntax block => block.Statements.Count > 0 ? block.Statements[0] : block,
            _ => syntax
        };
    }

    // Lowered control flow may carry a sibling arm's span. Prefer original
    // mappings across all models before considering propagated syntax.
    private SyntaxNode? TryGetSyntax(BoundNode? node)
        => TryGetOriginalSyntax(node) ?? Resolve(node, original: false);

    private SyntaxNode? TryGetOriginalSyntax(BoundNode? node) => Resolve(node, original: true);

    private SyntaxNode? Resolve(BoundNode? node, bool original)
    {
        if (node is null)
            return null;

        if (_primary is not null)
        {
            var syntax = original ? _primary.GetOriginalSyntax(node) : _primary.GetSyntax(node);
            if (syntax is not null)
                return syntax;
        }

        // Synthesized entry points can be bound in another tree.
        _others ??= OtherModels();
        foreach (var model in _others)
        {
            var syntax = original ? model.GetOriginalSyntax(node) : model.GetSyntax(node);
            if (syntax is not null)
                return syntax;
        }

        return null;
    }

    private List<SemanticModel> OtherModels()
    {
        List<SemanticModel> models = [];
        foreach (var tree in _compilation.SyntaxTrees)
        {
            if (!ReferenceEquals(tree, _primary?.SyntaxTree))
                models.Add(_compilation.GetSemanticModel(tree));
        }
        return models;
    }

    internal SyntaxNode? Find(BoundStatement statement)
    {
        var matchSpecific = TryGetMatchSequencePointSyntax(statement);
        if (matchSpecific is not null)
            return NormalizeMatchSequencePointSyntax(matchSpecific);

        if (statement is BoundBlockStatement block)
        {
            foreach (var child in block.Statements)
            {
                if (Find(child) is { } mapped)
                    return mapped;
            }

            return NormalizeSequencePointSyntax(TryGetSyntax(block));
        }

        var raw = TryGetSyntax(statement);
        var direct = NormalizeSequencePointSyntax(raw);
        if (direct is not null)
            return direct;

        var fallback = statement switch
        {
            BoundExpressionStatement expression => raw ?? TryGetSyntax(expression.Expression),
            BoundAssignmentStatement assignment => raw ?? TryGetSyntax(assignment.Expression),
            BoundReturnStatement { Expression: not null } returnStatement => TryGetSyntax(returnStatement.Expression),
            BoundThrowStatement { Expression: not null } throwStatement => TryGetSyntax(throwStatement.Expression),
            BoundIfStatement ifStatement => TryGetSyntax(ifStatement.Condition)
                ?? Find(ifStatement.ThenNode)
                ?? (ifStatement.ElseNode is null ? null : Find(ifStatement.ElseNode)),
            BoundLocalDeclarationStatement local => raw ?? FirstInitializer(local),
            _ => null
        };

        return NormalizeSequencePointSyntax(fallback ?? TryFindSequencePointSyntax(statement));
    }

    private SyntaxNode? FirstInitializer(BoundLocalDeclarationStatement local)
    {
        foreach (var declarator in local.Declarators)
        {
            if (TryGetSyntax(declarator.Initializer) is { } syntax)
                return syntax;
        }
        return null;
    }

    private SyntaxNode? NormalizeMatchSequencePointSyntax(SyntaxNode syntax)
    {
        if (syntax is MatchArmSyntax armSyntax)
            return GetMatchArmEntrySyntax(armSyntax);

        if (syntax is WhenClauseSyntax whenClause)
            return whenClause.Guard as SyntaxNode;

        if (syntax.GetAncestor<MatchArmSyntax>() is not null)
            return syntax;

        if (syntax is MatchExpressionSyntax or PostfixMatchExpressionSyntax or MatchStatementSyntax)
            return syntax;

        return NormalizeSequencePointSyntax(syntax);
    }

    private SyntaxNode? TryGetMatchSequencePointSyntax(BoundStatement statement)
    {
        if (statement is BoundBlockStatement block &&
            TryGetEnclosingMatchSyntax(block) is { } firstMatchSyntax)
        {
            return firstMatchSyntax;
        }

        if (statement is BoundIfStatement branch)
        {
            var arm = TryGetMatchArmSyntax(branch.ThenNode);
            if (arm?.WhenClause is { } clause)
                return clause.Guard;

            if (branch.Condition is BoundIsPatternExpression pattern && PatternArm(pattern) is { } patternArm)
                return GetMatchSyntax(patternArm);

            return GetMatchSyntax(arm);
        }

        if (statement is BoundAssignmentStatement { Expression: BoundLocalAssignmentExpression assignment } &&
            OriginalArm(assignment.Right) is { } assignmentArm)
            return GetMatchArmEntrySyntax(assignmentArm);

        if (statement is BoundLocalDeclarationStatement local && IsMatchScrutineeLocalDeclaration(local))
        {
            foreach (var declarator in local.Declarators)
            {
                if (GetMatchSyntax(TryGetOriginalSyntax(declarator.Initializer)) is { } syntax)
                    return syntax;
            }
        }

        return null;
    }

    private static bool IsMatchScrutineeLocalDeclaration(BoundLocalDeclarationStatement localDeclaration)
    {
        foreach (var declarator in localDeclaration.Declarators)
        {
            if (declarator.Local.Name.StartsWith("<match_scrutinee>", StringComparison.Ordinal))
                return true;
        }

        return false;
    }

    private static SyntaxNode GetMatchArmEntrySyntax(MatchArmSyntax armSyntax)
    {
        if (armSyntax.Expression is BlockSyntax block && block.Statements.Count > 0)
            return block.Statements[0];

        return armSyntax.Expression;
    }

    private static SyntaxNode? GetMatchSyntax(SyntaxNode? syntax)
        => syntax.GetAncestor<MatchStatementSyntax>()
            ?? syntax.GetAncestor<MatchExpressionSyntax>()
            ?? (SyntaxNode?)syntax.GetAncestor<PostfixMatchExpressionSyntax>();

    private MatchArmSyntax? OriginalArm(BoundNode? node)
        => TryGetOriginalSyntax(node).GetAncestor<MatchArmSyntax>();

    private MatchArmSyntax? PatternArm(BoundIsPatternExpression condition)
        => OriginalArm(condition.Pattern) ?? OriginalArm(condition) ?? OriginalArm(condition.Expression);

    private MatchArmSyntax? TryGetMatchArmSyntax(BoundStatement statement)
    {
        switch (statement)
        {
            case BoundAssignmentStatement { Expression: BoundLocalAssignmentExpression localAssignment }:
                return OriginalArm(localAssignment.Right);

            case BoundExpressionStatement expressionStatement:
                return OriginalArm(expressionStatement.Expression);

            case BoundReturnStatement { Expression: not null } returnStatement:
                return OriginalArm(returnStatement.Expression);

            case BoundThrowStatement { Expression: not null } throwStatement:
                return OriginalArm(throwStatement.Expression);

            case BoundBlockStatement blockStatement:
                foreach (var child in blockStatement.Statements)
                {
                    if (TryGetMatchArmSyntax(child) is { } nestedArm)
                        return nestedArm;
                }

                return null;

            default:
                return null;
        }
    }

    private SyntaxNode? TryGetEnclosingMatchSyntax(BoundBlockStatement block)
    {
        foreach (var childStatement in block.Statements)
        {
            if (childStatement is BoundIfStatement { Condition: BoundIsPatternExpression patternCondition } &&
                PatternArm(patternCondition) is { } armSyntax &&
                GetMatchSyntax(armSyntax) is { } matchSyntax)
            {
                return matchSyntax;
            }

            if (GetMatchSyntax(TryGetOriginalSyntax(childStatement)) is { } enclosing)
                return enclosing;
        }

        return null;
    }

    private SyntaxNode? TryFindSequencePointSyntax(BoundStatement statement)
    {
        var finder = new SequencePointSyntaxFinder(this);
        finder.VisitStatement(statement);
        return finder.Result;
    }

    private SyntaxNode? NormalizeSequencePointSyntax(SyntaxNode? syntax)
    {
        if (syntax is null)
            return null;

        StatementSyntax? statement = null;
        InvocationExpressionSyntax? invocation = null;
        var inMatch = false;
        for (var current = syntax; current is not null; current = current.Parent)
        {
            invocation ??= current as InvocationExpressionSyntax;
            if (current is MatchExpressionSyntax or PostfixMatchExpressionSyntax or MatchStatementSyntax or MatchArmSyntax or WhenClauseSyntax)
                inMatch = true;
            if (statement is null && current is ExpressionStatementSyntax or LocalDeclarationStatementSyntax or
                AssignmentStatementSyntax or ReturnStatementSyntax or ThrowStatementSyntax or YieldStatementSyntax or UseDeclarationStatementSyntax)
                statement = (StatementSyntax)current;
        }

        if (!inMatch && statement is not null && CanLift(statement))
            return statement;

        // For expression statements, prefer statement-level mapping so debugger
        // highlighting covers the full executable line.
        if (invocation?.Parent is ExpressionStatementSyntax invocationStatement &&
            CanLift(invocationStatement))
            return invocationStatement;

        // Otherwise, when syntax mapping lands on a nested node inside an invocation
        // (for example the receiver identifier `Console`), lift to the invocation
        // expression to avoid token-only highlighting.
        if (invocation is not null &&
            !ReferenceEquals(invocation, syntax) &&
            CanLift(invocation))
            return invocation;

        return syntax switch
        {
            MethodDeclarationSyntax method => method.Body is { } methodBody
                ? methodBody.Statements.FirstOrDefault()
                : (SyntaxNode?)method.ExpressionBody?.Expression ?? method,
            FunctionStatementSyntax function => function.Body is { } functionBody
                ? functionBody.Statements.FirstOrDefault()
                : (SyntaxNode?)function.ExpressionBody?.Expression ?? function,
            FunctionExpressionSyntax lambda => lambda.Body switch
            {
                { Statements.Count: > 0 } block => block.Statements[0],
                { } block => block,
                _ => (SyntaxNode?)lambda.ExpressionBody?.Expression ?? lambda
            },
            CompilationUnitSyntax compilationUnit => (SyntaxNode?)MethodBodyGenerator.GetTopLevelStatements(compilationUnit).FirstOrDefault() ?? compilationUnit,
            BlockStatementSyntax => null,
            _ => syntax
        };
    }

    private bool CanLift(SyntaxNode syntax) => _lambda is null || _lambda.Span.Contains(syntax.Span);

    private sealed class SequencePointSyntaxFinder(SequencePointSource owner) : BoundTreeWalker
    {
        public SyntaxNode? Result { get; private set; }

        public override void VisitStatement(BoundStatement statement)
        {
            if (TryCapture(statement))
                return;

            base.VisitStatement(statement);
        }

        public override void VisitExpression(BoundExpression node)
        {
            if (TryCapture(node))
                return;

            base.VisitExpression(node);
        }

        public override void VisitPattern(BoundPattern node)
        {
            if (TryCapture(node))
                return;

            base.VisitPattern(node);
        }

        public override void VisitVariableDeclarator(BoundVariableDeclarator node)
        {
            if (TryCapture(node))
                return;

            base.VisitVariableDeclarator(node);
        }

        public override void VisitCatchClause(BoundCatchClause node)
        {
            if (TryCapture(node))
                return;

            base.VisitCatchClause(node);
        }

        private bool TryCapture(BoundNode node)
        {
            if (Result is not null)
                return true;

            var syntax = owner.TryGetSyntax(node);
            if (syntax is null || syntax.Span.Length == 0 || syntax.SyntaxTree is null)
                return false;

            var location = syntax.GetLocation();
            if (!location.IsInSource)
                return false;

            Result = syntax;
            return true;
        }
    }
}
