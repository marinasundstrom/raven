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

        if (firstStatement.Parent != lastStatement.Parent || firstStatement.Parent is not BlockStatementSyntax block)
            return new DataFlowAnalysis { Succeeded = false };

        var startIndex = block.Statements.IndexOf(firstStatement);
        var endIndex = block.Statements.IndexOf(lastStatement);

        if (startIndex == -1 || endIndex == -1 || startIndex > endIndex)
            return new DataFlowAnalysis { Succeeded = false };

        var assignedBeforeRegion = new HashSet<Symbol>();
        for (int i = 0; i < startIndex; i++)
        {
            var stmt = block.Statements[i];
            var preCollector = new AssignmentCollector(this);
            preCollector.Visit(stmt);
            assignedBeforeRegion.UnionWith(preCollector.Written);
        }

        var collector = new DataFlowWalker(this);

        var globalAssigned = GetAssignedBeforeGlobalStatement(block);
        if (globalAssigned is not null)
            assignedBeforeRegion.UnionWith(globalAssigned);

        collector.SetInitialAssigned(assignedBeforeRegion);

        for (int i = startIndex; i <= endIndex; i++)
            collector.Visit(block.Statements[i]);

        return collector.ToResult();
    }

    private HashSet<Symbol>? GetAssignedBeforeGlobalStatement(SyntaxNode node)
    {
        var globalStatement = node.AncestorsAndSelf().OfType<GlobalStatementSyntax>().FirstOrDefault();
        if (globalStatement is null)
            return null;

        if (globalStatement.Parent is not CompilationUnitSyntax compilationUnit)
            return null;

        var globalStatements = compilationUnit.Members.OfType<GlobalStatementSyntax>().ToList();
        var index = globalStatements.IndexOf(globalStatement);
        if (index <= 0)
            return new HashSet<Symbol>();

        var assignedBefore = new HashSet<Symbol>();
        for (var i = 0; i < index; i++)
        {
            var statement = globalStatements[i].Statement;
            var collector = new AssignmentCollector(this);
            collector.Visit(statement);
            assignedBefore.UnionWith(collector.Written);
        }

        return assignedBefore;
    }
}

internal sealed class AssignmentCollector : SyntaxWalker
{
    private readonly SemanticModel _semanticModel;
    public readonly HashSet<Symbol> Written = new();

    public AssignmentCollector(SemanticModel semanticModel)
    {
        _semanticModel = semanticModel;
    }

    public override void VisitAssignmentStatement(AssignmentStatementSyntax node)
    {
        if (_semanticModel.GetBoundNode(node) is BoundAssignmentStatement bound)
        {
            CollectAssignedLocals(bound.Expression);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(_semanticModel, node.Left))
                Written.Add(local);
        }

        base.VisitAssignmentStatement(node);
    }

    public override void VisitAssignmentExpression(AssignmentExpressionSyntax node)
    {
        if (_semanticModel.GetBoundNode(node) is BoundAssignmentExpression bound)
        {
            CollectAssignedLocals(bound);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(_semanticModel, node.Left))
                Written.Add(local);
        }

        base.VisitAssignmentExpression(node);
    }

    public override void VisitVariableDeclarator(VariableDeclaratorSyntax node)
    {
        var bound = _semanticModel.GetBoundNode(node) as BoundLocalAccess;
        if (bound?.Symbol is LocalSymbol local)
            Written.Add(local);

        if (node.Initializer is not null)
            Visit(node.Initializer.Value);

        base.VisitVariableDeclarator(node);
    }

    public override void VisitLocalDeclarationStatement(LocalDeclarationStatementSyntax node)
    {
        foreach (var declarator in node.Declaration.Declarators)
        {
            if (_semanticModel.GetDeclaredSymbol(declarator) is LocalSymbol local)
                Written.Add(local);
        }

        base.VisitLocalDeclarationStatement(node);
    }

    private void CollectAssignedLocals(BoundAssignmentExpression? assignment)
    {
        switch (assignment)
        {
            case null:
                return;
            case BoundLocalAssignmentExpression localAssignment:
                Written.Add(localAssignment.Local);
                break;
            case BoundPatternAssignmentExpression patternAssignment:
                CollectAssignedLocals(patternAssignment.Pattern);
                break;
        }
    }

    private void CollectAssignedLocals(BoundPattern pattern)
    {
        switch (pattern)
        {
            case BoundDeclarationPattern declaration when declaration.Designator is BoundSingleVariableDesignator single:
                Written.Add(single.Local);
                break;
            case BoundPositionalPattern tuple:
                foreach (var element in tuple.Elements)
                    CollectAssignedLocals(element);
                break;
            case BoundDictionaryPattern dictionary:
                foreach (var entry in dictionary.Entries)
                    CollectAssignedLocals(entry.Pattern);
                break;
            case BoundBinaryPattern binary:
                CollectAssignedLocals(binary.Left);
                CollectAssignedLocals(binary.Right);
                break;
            case BoundUnaryPattern unary:
                CollectAssignedLocals(unary.Pattern);
                break;
            default:
                foreach (var designator in pattern.GetDesignators())
                {
                    if (designator is BoundSingleVariableDesignator nested)
                        Written.Add(nested.Local);
                }
                break;
        }
    }
}

internal sealed class DataFlowWalker : SyntaxWalker
{
    private readonly SemanticModel _semanticModel;

    private readonly HashSet<Symbol> _variablesDeclared = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _readInside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _readOutside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _writtenOutside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _dataFlowsOut = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _captured = new(SymbolEqualityComparer.Default);

    private HashSet<Symbol> _writtenInside = new(SymbolEqualityComparer.Default);
    private readonly HashSet<Symbol> _dataFlowsIn = new(SymbolEqualityComparer.Default);
    private HashSet<Symbol> _definitelyAssignedOnEntry = new(SymbolEqualityComparer.Default);
    private HashSet<Symbol> _definitelyAssignedOnExit = new(SymbolEqualityComparer.Default);
    private HashSet<Symbol> _assignedOnEntry = new(SymbolEqualityComparer.Default);

    public Compilation Compilation => _semanticModel.Compilation;

    public DataFlowWalker(SemanticModel semanticModel)
    {
        _semanticModel = semanticModel;
    }

    public override void VisitBlock(BlockSyntax node)
    {
        _definitelyAssignedOnEntry = _writtenInside.Union(_assignedOnEntry).ToHashSet(SymbolEqualityComparer.Default);

        foreach (var statement in node.Statements)
            Visit(statement);

        _definitelyAssignedOnExit = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);
    }

    public override void VisitBlockStatement(BlockStatementSyntax node)
    {
        _definitelyAssignedOnEntry = _writtenInside.Union(_assignedOnEntry).ToHashSet(SymbolEqualityComparer.Default);

        foreach (var statement in node.Statements)
            Visit(statement);

        _definitelyAssignedOnExit = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);
    }

    public override void VisitVariableDeclarator(VariableDeclaratorSyntax node)
    {
        if (_semanticModel.GetDeclaredSymbol(node) is LocalSymbol symbol)
            _variablesDeclared.Add(symbol);

        base.VisitVariableDeclarator(node);
    }

    public override void VisitSingleVariableDesignation(SingleVariableDesignationSyntax node)
    {
        if (_semanticModel.GetDeclaredSymbol(node) is LocalSymbol symbol)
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
        var bound = _semanticModel.GetBoundNode(node);
        var symbol = bound?.GetSymbolInfo().Symbol;

        if (symbol is LocalSymbol local)
        {
            _readInside.Add(local);
            if (!_writtenInside.Contains(local) && !_assignedOnEntry.Contains(local))
                _dataFlowsIn.Add(local);
        }

        base.VisitMemberAccessExpression(node);
    }

    public override void VisitMemberBindingExpression(MemberBindingExpressionSyntax node)
    {
        var bound = _semanticModel.GetBoundNode(node);
        var symbol = bound?.GetSymbolInfo().Symbol;

        if (symbol is LocalSymbol local)
        {
            _readInside.Add(local);
            if (!_writtenInside.Contains(local) && !_assignedOnEntry.Contains(local))
                _dataFlowsIn.Add(local);
        }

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
        var bound = _semanticModel.GetBoundNode(node);
        var symbol = bound?.GetSymbolInfo().Symbol;

        if (symbol is LocalSymbol local)
        {
            _readInside.Add(local);
            if (!_writtenInside.Contains(local) && !_assignedOnEntry.Contains(local))
                _dataFlowsIn.Add(local);
        }
        else if (symbol is ParameterSymbol param)
        {
            _readInside.Add(param);
            if (!_writtenInside.Contains(param) && !_assignedOnEntry.Contains(param))
                _dataFlowsIn.Add(param);
        }

        base.VisitIdentifierName(node);
    }

    public override void VisitAssignmentExpression(AssignmentExpressionSyntax node)
    {
        if (_semanticModel.GetBoundNode(node) is BoundAssignmentExpression bound)
        {
            MarkAssigned(bound);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(_semanticModel, node.Left))
            {
                _writtenInside.Add(local);
                _dataFlowsOut.Add(local);
            }
        }

        Visit(node.Right);
    }

    public override void VisitAssignmentStatement(AssignmentStatementSyntax node)
    {
        if (_semanticModel.GetBoundNode(node) is BoundAssignmentStatement bound)
        {
            MarkAssigned(bound.Expression);
        }
        else
        {
            foreach (var local in DataFlowAnalysisHelpers.GetAssignedLocals(_semanticModel, node.Left))
            {
                _writtenInside.Add(local);
                _dataFlowsOut.Add(local);
            }
        }

        Visit(node.Right);
    }

    public override void VisitIfExpression(IfExpressionSyntax node)
    {
        Visit(node.Condition);

        var writtenBefore = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);
        Visit(node.Expression);
        var writtenAfterThen = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);

        _writtenInside.Clear();
        foreach (var sym in writtenBefore)
            _writtenInside.Add(sym);

        if (node.ElseClause is not null)
            Visit(node.ElseClause);

        _writtenInside.IntersectWith(writtenAfterThen);
    }

    public override void VisitIfPatternExpression(IfPatternExpressionSyntax node)
    {
        Visit(node.Value);

        var writtenBefore = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);
        Visit(node.Expression);
        var writtenAfterThen = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);

        _writtenInside.Clear();
        foreach (var sym in writtenBefore)
            _writtenInside.Add(sym);

        if (node.ElseClause is not null)
            Visit(node.ElseClause);

        _writtenInside.IntersectWith(writtenAfterThen);
    }

    public override void VisitIfPatternStatement(IfPatternStatementSyntax node)
    {
        Visit(node.Expression);

        var writtenBefore = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);
        Visit(node.ThenStatement);
        var writtenAfterThen = _writtenInside.ToHashSet(SymbolEqualityComparer.Default);

        _writtenInside.Clear();
        foreach (var sym in writtenBefore)
            _writtenInside.Add(sym);

        if (node.ElseClause is not null)
            Visit(node.ElseClause.Statement);

        _writtenInside.IntersectWith(writtenAfterThen);
    }

    public override void VisitWhilePatternStatement(WhilePatternStatementSyntax node)
    {
        Visit(node.Expression);
        var assignedBefore = _writtenInside.Union(_assignedOnEntry).ToHashSet(SymbolEqualityComparer.Default);

        _assignedOnEntry = assignedBefore;
        _writtenInside = assignedBefore.ToHashSet(SymbolEqualityComparer.Default);

        Visit(node.Statement);
    }

    public override void VisitWhileStatement(WhileStatementSyntax node)
    {
        Visit(node.Condition);
        var assignedBefore = _writtenInside.Union(_assignedOnEntry).ToHashSet(SymbolEqualityComparer.Default);

        _assignedOnEntry = assignedBefore;
        _writtenInside = assignedBefore.ToHashSet(SymbolEqualityComparer.Default);

        Visit(node.Statement);
    }

    public override void VisitForStatement(ForStatementSyntax node)
    {
        if (node.Target is not null)
            Visit(node.Target);

        Visit(node.Expression);
        if (node.StepExpression is not null)
            Visit(node.StepExpression);

        var assignedBefore = _writtenInside.Union(_assignedOnEntry).ToHashSet(SymbolEqualityComparer.Default);

        _assignedOnEntry = assignedBefore;
        _writtenInside = assignedBefore.ToHashSet(SymbolEqualityComparer.Default);

        Visit(node.Body);
    }

    public void SetInitialAssigned(HashSet<Symbol> assigned)
    {
        _assignedOnEntry = assigned;
    }

    private void MarkAssigned(BoundAssignmentExpression? assignment)
    {
        switch (assignment)
        {
            case null:
                return;
            case BoundLocalAssignmentExpression localAssignment:
                _writtenInside.Add(localAssignment.Local);
                _dataFlowsOut.Add(localAssignment.Local);
                break;
            case BoundPatternAssignmentExpression patternAssignment:
                foreach (var local in GetPatternLocals(patternAssignment.Pattern))
                {
                    _writtenInside.Add(local);
                    _dataFlowsOut.Add(local);
                }
                break;
        }
    }

    private static IEnumerable<LocalSymbol> GetPatternLocals(BoundPattern pattern)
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
            DefinitelyAssignedOnExit = _definitelyAssignedOnExit.ToImmutableArray(),
            ReadInside = _readInside.ToImmutableArray(),
            ReadOutside = _readOutside.ToImmutableArray(),
            VariablesDeclared = _variablesDeclared.ToImmutableArray(),
            WrittenInside = _writtenInside.ToImmutableArray(),
            WrittenOutside = _writtenOutside.ToImmutableArray(),
            Succeeded = true
        };
    }
}

static class DataFlowAnalysisHelpers
{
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
