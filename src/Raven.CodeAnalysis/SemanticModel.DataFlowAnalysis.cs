using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    public DataFlowAnalysis AnalyzeDataFlow(ExpressionSyntax expression)
    {
        ValidateSyntaxNode(expression, nameof(expression));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        var collector = new DataFlowWalker(this);

        var assignedBefore = GetAssignedBeforeGlobalStatement(expression);
        if (assignedBefore is not null)
            collector.SetInitialAssigned(assignedBefore);

        collector.Visit(expression);
        return collector.ToResult();
    }

    public DataFlowAnalysis AnalyzeDataFlow(StatementSyntax statement)
    {
        ValidateSyntaxNode(statement, nameof(statement));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        var collector = new DataFlowWalker(this);
        var assignedBefore = GetAssignedBeforeGlobalStatement(statement);
        if (assignedBefore is not null)
            collector.SetInitialAssigned(assignedBefore);
        collector.Visit(statement);
        return collector.ToResult();
    }

    public DataFlowAnalysis AnalyzeDataFlow(StatementSyntax firstStatement, StatementSyntax lastStatement)
    {
        ValidateSyntaxNode(firstStatement, nameof(firstStatement));
        ValidateSyntaxNode(lastStatement, nameof(lastStatement));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);

        if (!ControlFlowRegion.IsValidRange(firstStatement, lastStatement))
            return new DataFlowAnalysis { Succeeded = false };

        var block = firstStatement.Parent!;
        var statements = block is BlockStatementSyntax body ? body.Statements : ((BlockSyntax)block).Statements;
        var prefix = new AssignmentCollector(this);
        CollectEarlierGlobals(block.AncestorsAndSelf().OfType<GlobalStatementSyntax>().FirstOrDefault(), prefix);
        var collector = new DataFlowWalker(this);
        foreach (var statement in statements)
        {
            if (statement.Position < firstStatement.Position)
            {
                prefix.Visit(statement);
                continue;
            }

            if (statement.Position == firstStatement.Position)
                collector.SetInitialAssigned(prefix.Written);

            collector.Visit(statement);
            if (statement.Position == lastStatement.Position)
                return collector.ToResult();
        }

        return new DataFlowAnalysis { Succeeded = false };
    }

    private HashSet<Symbol>? GetAssignedBeforeGlobalStatement(SyntaxNode node)
    {
        if (node.AncestorsAndSelf().OfType<GlobalStatementSyntax>().FirstOrDefault() is not { } global)
            return null;

        var prefix = new AssignmentCollector(this);
        CollectEarlierGlobals(global, prefix);
        return prefix.Written;
    }

    private static void CollectEarlierGlobals(GlobalStatementSyntax? global, AssignmentCollector prefix)
    {
        if (global?.Parent is not CompilationUnitSyntax unit)
            return;

        foreach (var member in unit.Members)
        {
            if (member.Position >= global.Position)
                break;

            if (member is GlobalStatementSyntax earlier)
                prefix.Visit(earlier.Statement);
        }
    }
}

internal sealed class AssignmentCollector(SemanticModel semanticModel) : SyntaxWalker
{
    public HashSet<Symbol> Written { get; } = new(SymbolEqualityComparer.Default);

    public override void VisitAssignmentStatement(AssignmentStatementSyntax node)
    {
        if (semanticModel.GetBoundNode(node) is BoundAssignmentStatement bound)
        {
            CollectAssignedLocals(bound.Expression);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(semanticModel, node.Left))
                Written.Add(local);
        }

        base.VisitAssignmentStatement(node);
    }

    public override void VisitAssignmentExpression(AssignmentExpressionSyntax node)
    {
        if (semanticModel.GetBoundNode(node) is BoundAssignmentExpression bound)
        {
            CollectAssignedLocals(bound);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(semanticModel, node.Left))
                Written.Add(local);
        }

        base.VisitAssignmentExpression(node);
    }

    public override void VisitLocalDeclarationStatement(LocalDeclarationStatementSyntax node)
    {
        foreach (var declarator in node.Declaration.Declarators)
        {
            if (declarator.Initializer is not null && semanticModel.GetDeclaredSymbol(declarator) is LocalSymbol local)
                Written.Add(local);
        }
    }

    private void CollectAssignedLocals(BoundAssignmentExpression? assignment)
    {
        switch (assignment)
        {
            case BoundLocalAssignmentExpression local:
                Written.Add(local.Local);
                break;
            case BoundPatternAssignmentExpression pattern:
                Written.UnionWith(DataFlowAnalysisHelpers.GetPatternLocals(pattern.Pattern));
                break;
        }
    }
}

internal sealed class DataFlowWalker(SemanticModel semanticModel) : SyntaxWalker
{
    private readonly HashSet<Symbol> _variablesDeclared = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _readInside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _readOutside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _writtenOutside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _dataFlowsOut = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _captured = new(SymbolEqualityComparer.Default);

    private HashSet<Symbol> _writtenInside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _dataFlowsIn = new(SymbolEqualityComparer.Default);
    private HashSet<Symbol> _definitelyAssignedOnEntry = new(SymbolEqualityComparer.Default);
    private HashSet<Symbol> _assignedOnEntry = new(SymbolEqualityComparer.Default);

    public Compilation Compilation => semanticModel.Compilation;

    public override void VisitBlock(BlockSyntax node)
    {
        foreach (var statement in node.Statements)
            Visit(statement);
    }

    public override void VisitBlockStatement(BlockStatementSyntax node)
    {
        foreach (var statement in node.Statements)
            Visit(statement);
    }

    public override void VisitLocalDeclarationStatement(LocalDeclarationStatementSyntax node)
    {
        foreach (var declarator in node.Declaration.Declarators)
            Visit(declarator);
    }

    public override void VisitVariableDeclarator(VariableDeclaratorSyntax node)
    {
        Visit(node.Initializer?.Value);
        if (semanticModel.GetDeclaredSymbol(node) is LocalSymbol symbol)
        {
            _variablesDeclared.Add(symbol);
            if (node.Initializer is not null)
                _writtenInside.Add(symbol);
        }
    }

    public override void VisitSingleVariableDesignation(SingleVariableDesignationSyntax node)
    {
        if (semanticModel.GetDeclaredSymbol(node) is LocalSymbol symbol)
            _variablesDeclared.Add(symbol);

        base.VisitSingleVariableDesignation(node);
    }

    public override void VisitInfixOperatorExpression(InfixOperatorExpressionSyntax node)
    {
        Visit(node.Left);
        Visit(node.Right);
        base.VisitInfixOperatorExpression(node);
    }

    public override void VisitMemberAccessExpression(MemberAccessExpressionSyntax node)
    {
        var bound = semanticModel.GetBoundNode(node);
        var symbol = bound?.GetSymbolInfo().Symbol;

        if (symbol is LocalSymbol local)
            RecordRead(local);

        base.VisitMemberAccessExpression(node);
    }

    public override void VisitMemberBindingExpression(MemberBindingExpressionSyntax node)
    {
        var bound = semanticModel.GetBoundNode(node);
        var symbol = bound?.GetSymbolInfo().Symbol;

        if (symbol is LocalSymbol local)
            RecordRead(local);

        base.VisitMemberBindingExpression(node);
    }

    public override void VisitInvocationExpression(InvocationExpressionSyntax node)
    {
        Visit(node.Expression);

        foreach (var arg in node.ArgumentList.Arguments)
            Visit(arg.Expression);

        base.VisitInvocationExpression(node);
    }

    public override void VisitIdentifierName(IdentifierNameSyntax node)
    {
        var bound = semanticModel.GetBoundNode(node);
        var symbol = bound?.GetSymbolInfo().Symbol;

        if (symbol is LocalSymbol local)
            RecordRead(local);
        else if (symbol is ParameterSymbol param)
            RecordRead(param);

        base.VisitIdentifierName(node);
    }

    public override void VisitAssignmentExpression(AssignmentExpressionSyntax node)
    {
        if (semanticModel.GetBoundNode(node) is BoundAssignmentExpression bound)
        {
            MarkAssigned(bound);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(semanticModel, node.Left))
                RecordWrite(local);
        }

        Visit(node.Right);
    }

    public override void VisitAssignmentStatement(AssignmentStatementSyntax node)
    {
        if (semanticModel.GetBoundNode(node) is BoundAssignmentStatement bound)
        {
            MarkAssigned(bound.Expression);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(semanticModel, node.Left))
                RecordWrite(local);
        }

        Visit(node.Right);
    }

    public override void VisitIfExpression(IfExpressionSyntax node)
    {
        Visit(node.Condition);
        VisitBranches(node.Expression, node.ElseClause);
    }

    public override void VisitIfPatternExpression(IfPatternExpressionSyntax node)
    {
        Visit(node.Value);
        VisitBranches(node.Expression, node.ElseClause);
    }

    public override void VisitIfPatternStatement(IfPatternStatementSyntax node)
    {
        Visit(node.Expression);
        VisitBranches(node.ThenStatement, node.ElseClause?.Statement);
    }

    private void VisitBranches(SyntaxNode thenBranch, SyntaxNode? elseBranch)
    {
        var before = _writtenInside;
        _writtenInside = new HashSet<Symbol>(before, SymbolEqualityComparer.Default);
        Visit(thenBranch);
        var afterThen = _writtenInside;
        _writtenInside = before;
        Visit(elseBranch);
        _writtenInside.IntersectWith(afterThen);
    }

    public override void VisitWhilePatternStatement(WhilePatternStatementSyntax node)
    {
        Visit(node.Expression);
        VisitLoopBody(node.Statement);
    }

    public override void VisitWhileStatement(WhileStatementSyntax node)
    {
        Visit(node.Condition);
        VisitLoopBody(node.Statement);
    }

    public override void VisitForStatement(ForStatementSyntax node)
    {
        Visit(node.Target);
        Visit(node.Expression);
        Visit(node.StepExpression);
        VisitLoopBody(node.Body);
    }

    private void VisitLoopBody(SyntaxNode body)
    {
        _assignedOnEntry = _writtenInside.Union(_assignedOnEntry).ToHashSet(SymbolEqualityComparer.Default);
        _writtenInside = new HashSet<Symbol>(_assignedOnEntry, SymbolEqualityComparer.Default);
        Visit(body);
    }

    public void SetInitialAssigned(HashSet<Symbol> assigned)
    {
        _definitelyAssignedOnEntry = assigned;
        _assignedOnEntry = assigned;
    }

    private void RecordRead(Symbol symbol)
    {
        _readInside.Add(symbol);
        if (!_writtenInside.Contains(symbol) && !_assignedOnEntry.Contains(symbol))
            _dataFlowsIn.Add(symbol);
    }

    private void MarkAssigned(BoundAssignmentExpression? assignment)
    {
        switch (assignment)
        {
            case BoundLocalAssignmentExpression local:
                RecordWrite(local.Local);
                break;
            case BoundPatternAssignmentExpression pattern:
                foreach (var symbol in DataFlowAnalysisHelpers.GetPatternLocals(pattern.Pattern))
                    RecordWrite(symbol);
                break;
        }
    }

    private void RecordWrite(LocalSymbol local)
    {
        _writtenInside.Add(local);
        _dataFlowsOut.Add(local);
    }

    public DataFlowAnalysis ToResult()
    {
        return new DataFlowAnalysis
        {
            AlwaysAssigned = ImmutableArray<Symbol>.Empty,
            Captured = _captured.ToImmutableArray(),
            CapturedInside = ImmutableArray<Symbol>.Empty,
            CapturedOutside = ImmutableArray<Symbol>.Empty,
            DataFlowsIn = _dataFlowsIn.ToImmutableArray(),
            DataFlowsOut = _dataFlowsOut.ToImmutableArray(),
            DefinitelyAssignedOnEntry = _definitelyAssignedOnEntry.ToImmutableArray(),
            DefinitelyAssignedOnExit = _definitelyAssignedOnEntry.Union(_writtenInside, SymbolEqualityComparer.Default).ToImmutableArray(),
            ReadInside = _readInside.ToImmutableArray(),
            ReadOutside = _readOutside.ToImmutableArray(),
            VariablesDeclared = _variablesDeclared.ToImmutableArray(),
            WrittenInside = _writtenInside.ToImmutableArray(),
            WrittenOutside = _writtenOutside.ToImmutableArray(),
            Succeeded = true
        };
    }
}

internal static class DataFlowAnalysisHelpers
{
    public static IEnumerable<LocalSymbol> GetPatternLocals(BoundPattern pattern)
    {
        switch (pattern)
        {
            case BoundDeclarationPattern declaration when declaration.Designator is BoundSingleVariableDesignator single:
                yield return single.Local;
                yield break;
            case BoundPositionalPattern tuple:
                foreach (var element in tuple.Elements)
                {
                    foreach (var local in GetPatternLocals(element))
                        yield return local;
                }
                yield break;
            case BoundDictionaryPattern dictionary:
                foreach (var entry in dictionary.Entries)
                {
                    foreach (var local in GetPatternLocals(entry.Pattern))
                        yield return local;
                }
                yield break;
            case BoundBinaryPattern binary:
                foreach (var local in GetPatternLocals(binary.Left))
                    yield return local;
                foreach (var local in GetPatternLocals(binary.Right))
                    yield return local;
                yield break;
            case BoundUnaryPattern unary:
                foreach (var local in GetPatternLocals(unary.Pattern))
                    yield return local;
                yield break;
        }

        foreach (var designator in pattern.GetDesignators())
        {
            if (designator is BoundSingleVariableDesignator nested)
                yield return nested.Local;
        }
    }

    public static IEnumerable<LocalSymbol> GetAssignedLocals(SemanticModel semanticModel, ExpressionOrPatternSyntax left)
    {
        // Existing-target deconstruction stages values in a block before its stores.
        // Report source locals from those stores, not synthesized capture locals.
        var bound = left.Parent is AssignmentStatementSyntax or AssignmentExpressionSyntax
            ? semanticModel.GetBoundNode(left.Parent)
            : null;
        var block = bound switch
        {
            BoundExpressionStatement { Expression: BoundBlockExpression expression } => expression,
            BoundBlockExpression expression => expression,
            _ => null
        };
        if (block is not null)
        {
            return block.Statements.OfType<BoundAssignmentStatement>()
                .Select(statement => statement.Expression)
                .OfType<BoundLocalAssignmentExpression>()
                .Select(assignment => assignment.Local)
                .Where(local => !local.IsImplicitlyDeclared);
        }

        return left switch
        {
            PatternSyntax pattern => GetAssignedLocals(semanticModel, pattern),
            ExpressionSyntax expression => GetAssignedLocals(semanticModel, expression),
            _ => Enumerable.Empty<LocalSymbol>()
        };
    }

    private static IEnumerable<LocalSymbol> GetAssignedLocals(SemanticModel semanticModel, PatternSyntax pattern)
    {
        var seen = new HashSet<LocalSymbol>(SymbolEqualityComparer.Default);

        foreach (var identifier in pattern.DescendantNodesAndSelf().OfType<IdentifierNameSyntax>())
        {
            if (semanticModel.GetSymbolInfo(identifier).Symbol is LocalSymbol local &&
                !string.IsNullOrEmpty(local.Name) &&
                seen.Add(local))
            {
                yield return local;
            }
        }

        foreach (var designation in pattern.DescendantNodesAndSelf().OfType<SingleVariableDesignationSyntax>())
        {
            if (semanticModel.TryGetCachedBoundNode(designation) is BoundSingleVariableDesignator boundDesignator &&
                !string.IsNullOrEmpty(boundDesignator.Local.Name) &&
                seen.Add(boundDesignator.Local))
            {
                yield return boundDesignator.Local;
                continue;
            }

            if (semanticModel.GetDeclaredSymbol(designation) is LocalSymbol declaredLocal &&
                !string.IsNullOrEmpty(declaredLocal.Name) &&
                seen.Add(declaredLocal))
            {
                yield return declaredLocal;
                continue;
            }

            if (designation.Parent is VariablePatternSyntax variablePattern &&
                semanticModel.GetSymbolInfo(variablePattern).Symbol is LocalSymbol referencedLocal &&
                !string.IsNullOrEmpty(referencedLocal.Name) &&
                seen.Add(referencedLocal))
            {
                yield return referencedLocal;
                continue;
            }

            if (!designation.Identifier.IsMissing &&
                semanticModel.GetBinder(designation).LookupSymbol(designation.Identifier.ValueText) is LocalSymbol lookedUpLocal &&
                !string.IsNullOrEmpty(lookedUpLocal.Name) &&
                seen.Add(lookedUpLocal))
            {
                yield return lookedUpLocal;
                continue;
            }

            if (semanticModel.GetSymbolInfo(designation).Symbol is LocalSymbol designationLocal &&
                !string.IsNullOrEmpty(designationLocal.Name) &&
                seen.Add(designationLocal))
            {
                yield return designationLocal;
            }
        }
    }

    private static IEnumerable<LocalSymbol> GetAssignedLocals(SemanticModel semanticModel, ExpressionSyntax expression)
    {
        var seen = new HashSet<LocalSymbol>(SymbolEqualityComparer.Default);

        foreach (var local in GetAssignedLocalsCore(semanticModel, expression))
        {
            if (seen.Add(local))
                yield return local;
        }
    }

    private static IEnumerable<LocalSymbol> GetAssignedLocalsCore(SemanticModel semanticModel, ExpressionSyntax expression)
    {
        switch (expression)
        {
            case IdentifierNameSyntax identifier when semanticModel.GetSymbolInfo(identifier).Symbol is LocalSymbol local && !string.IsNullOrEmpty(local.Name):
                yield return local;
                yield break;
            case TupleExpressionSyntax tuple:
                foreach (var argument in tuple.Arguments)
                {
                    foreach (var local in GetAssignedLocals(semanticModel, argument.Expression))
                        yield return local;
                }
                yield break;
            case ParenthesizedExpressionSyntax parenthesized:
                foreach (var local in GetAssignedLocals(semanticModel, parenthesized.Expression))
                    yield return local;
                yield break;
        }
    }
}

public sealed class DataFlowAnalysis
{
    public ImmutableArray<Symbol> AlwaysAssigned { get; init; }
    public ImmutableArray<Symbol> Captured { get; init; }
    public ImmutableArray<Symbol> CapturedInside { get; init; }
    public ImmutableArray<Symbol> CapturedOutside { get; init; }
    public ImmutableArray<Symbol> DataFlowsIn { get; init; }
    public ImmutableArray<Symbol> DataFlowsOut { get; init; }
    public ImmutableArray<Symbol> DefinitelyAssignedOnEntry { get; init; }
    public ImmutableArray<Symbol> DefinitelyAssignedOnExit { get; init; }
    public ImmutableArray<Symbol> ReadInside { get; init; }
    public ImmutableArray<Symbol> ReadOutside { get; init; }
    public ImmutableArray<Symbol> VariablesDeclared { get; init; }
    public ImmutableArray<Symbol> WrittenInside { get; init; }
    public ImmutableArray<Symbol> WrittenOutside { get; init; }
    public bool Succeeded { get; init; }
}
