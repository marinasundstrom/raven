using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected readonly Dictionary<string, (SourceNamedTypeSymbol Symbol, int Depth)> _localTypes = new();
    protected int _expressionContextDepth;
    private BlockScope? _activeScope;

    private sealed class BlockScope(BlockScope? parent, int depth, int disposalStart)
    {
        public readonly BlockScope? Parent = parent;
        public readonly int Depth = depth;
        public readonly int DisposalStart = disposalStart;
        public List<(string Name, LocalSymbol? Symbol, int Depth)>? Locals;
        public List<(string Name, SourceNamedTypeSymbol? Symbol, int Depth)>? Types;
        public Dictionary<string, int>? FunctionCounts;
    }

    internal TypeSymbol? LocalTypeNamed(string name)
        => _localTypes.TryGetValue(name, out var local) ? local.Symbol : null;

    internal LocalSymbol? LocalNamed(string name)
        => _locals.TryGetValue(name, out var local) ? local.Symbol : null;

    internal LabelSymbol? LabelNamed(BlockDeclarationBinder origin, string name)
        => ReferenceEquals(_containingSymbol, origin._containingSymbol) && _labelsByName.TryGetValue(name, out var label)
            ? label.Symbol : null;

    internal IReadOnlyList<MethodSymbol>? FunctionsNamed(string name)
        => _functions.TryGetValue(name, out var functions) ? functions : null;

    protected abstract SourceNamedTypeSymbol ResolveLocalType(TypeDeclarationStatementSyntax statement);

    private BlockScope EnterBlockScope()
        => _activeScope = new BlockScope(_activeScope, ++_scopeDepth, _localsToDispose.Count);

    private void PrepareBlock(BlockScope scope, SyntaxNode block, SyntaxList<StatementSyntax> statements)
    {
        EnsureLabelsDeclared(block);
        foreach (var statement in statements)
        {
            SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
            if (statement is not TypeDeclarationStatementSyntax declaration)
                continue;

            var symbol = ResolveLocalType(declaration);
            if (_localTypes.TryGetValue(symbol.Name, out var prior) && prior.Depth == scope.Depth)
            {
                if (!IsSameLocalType(prior.Symbol, declaration))
                    _diagnostics.ReportTypeAlreadyDefined(symbol.Name, declaration.Declaration.Identifier.GetLocation());
                continue;
            }

            (scope.Types ??= new()).Add((symbol.Name, prior.Symbol, prior.Depth));
            _localTypes[symbol.Name] = (symbol, scope.Depth);
        }

        foreach (var statement in statements)
        {
            SemanticModel?.ThrowIfDiagnosticBindingCancellationRequested();
            if (statement is FunctionStatementSyntax function)
                DeclareBlockFunction(scope, function);
        }
    }

    private static bool IsSameLocalType(SourceNamedTypeSymbol symbol, TypeDeclarationStatementSyntax statement)
    {
        foreach (var reference in symbol.DeclaringSyntaxReferences)
        {
            if (reference.SyntaxTree == statement.SyntaxTree && reference.Span == statement.Declaration.Span)
                return true;
        }
        return false;
    }

    private ImmutableArray<LocalSymbol> BlockResources(BlockScope scope)
    {
        var count = _localsToDispose.Count - scope.DisposalStart;
        if (count == 0)
            return [];

        var resources = ImmutableArray.CreateBuilder<LocalSymbol>(count);
        for (var i = scope.DisposalStart; i < _localsToDispose.Count; i++)
            resources.Add(_localsToDispose[i].Local);
        return resources.MoveToImmutable();
    }

    private void ExitBlockScope(BlockScope scope)
    {
        if (_localsToDispose.Count > scope.DisposalStart)
            _localsToDispose.RemoveRange(scope.DisposalStart, _localsToDispose.Count - scope.DisposalStart);

        if (scope.Locals is { } locals)
        {
            for (var i = locals.Count - 1; i >= 0; i--)
            {
                var prior = locals[i];
                if (prior.Symbol is null)
                    _locals.Remove(prior.Name);
                else
                    _locals[prior.Name] = (prior.Symbol, prior.Depth);
            }
        }

        if (scope.Types is { } types)
        {
            foreach (var prior in types)
            {
                if (prior.Symbol is null)
                    _localTypes.Remove(prior.Name);
                else
                    _localTypes[prior.Name] = (prior.Symbol, prior.Depth);
            }
        }

        if (scope.FunctionCounts is { } counts)
        {
            foreach (var (name, count) in counts)
            {
                if (count == 0)
                    _functions.Remove(name);
                else if (_functions.TryGetValue(name, out var overloads) && overloads.Count > count)
                    overloads.RemoveRange(count, overloads.Count - count);
            }
        }

        _activeScope = scope.Parent;
        _scopeDepth--;
    }
}
