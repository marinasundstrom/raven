using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder(Symbol containingSymbol, Binder? parent) : Binder(parent)
{
    protected readonly Symbol _containingSymbol = containingSymbol;
    public override Symbol ContainingSymbol => _containingSymbol;

    protected readonly object _executionGate = new();
    protected readonly BlockDeclarationState _declarationState = new();
    protected readonly StatementDeclarationProgress _statementDeclarationProgress = new();

    protected abstract void DeclarePattern(PatternDeclarationAssignmentStatementSyntax statement);
    protected abstract void DeclareLocalType(TypeDeclarationStatementSyntax statement);

    protected bool TryGetDeclaredLocal(SyntaxNode syntax, [NotNullWhen(true)] out LocalSymbol? local)
        => _declarationState.TryGetDeclaredLocal(syntax, out local);

    protected void EnsurePrecedingStatementDeclarations(SyntaxNode node)
        => EnsurePreceding(node, inferLocals: false);

    internal void EnsurePrecedingStatementContextForSemanticQuery(SyntaxNode node)
        => EnsurePreceding(node, inferLocals: true);

    private void EnsurePreceding(SyntaxNode node, bool inferLocals)
    {
        var statement = node.FirstAncestorOrSelf<StatementSyntax>();
        if (statement?.Parent is not { } parent)
            return;

        var global = parent as GlobalStatementSyntax;
        var container = global is null ? parent : global.Parent;
        if (container is null)
            return;

        var limit = global?.Span.Start ?? statement.Span.Start;
        var seededThrough = _statementDeclarationProgress.GetSeededThrough(container);
        if (seededThrough < limit)
        {
            foreach (var child in container.ChildNodes())
            {
                var sibling = global is null ? child as StatementSyntax : (child as GlobalStatementSyntax)?.Statement;
                if (sibling is null)
                    continue;

                var start = child.Span.Start;
                if (start >= limit)
                    break;
                if (start <= seededThrough)
                    continue;

                EnsureStatementDeclarations(sibling, precedingReady: true);
                _statementDeclarationProgress.MarkSeededThrough(container, start);
            }
        }

        // All preceding declarations must be visible before inferring any initializer.
        if (!inferLocals || global is not null)
            return;

        foreach (var child in container.ChildNodes())
        {
            if (child is not StatementSyntax sibling)
                continue;
            if (sibling.Span.Start >= limit)
                break;
            if (sibling is LocalDeclarationStatementSyntax local && RequiresInference(local.Declaration))
                BindInferredLocals(local);
        }
    }

    private bool RequiresInference(VariableDeclarationSyntax declaration)
    {
        var allowsDiscard = AllowsDiscard(declaration);
        foreach (var declarator in declaration.Declarators)
        {
            if (declarator.TypeAnnotation is null && !(allowsDiscard && IsDiscardDeclarator(declarator)) &&
                (!TryGetDeclaredLocal(declarator, out var local) || !IsCompleteLocalDeclarationType(local.Type)))
                return true;
        }

        return false;
    }

    internal override void EnsureStatementDeclarations(StatementSyntax statement)
        => EnsureStatementDeclarations(statement, precedingReady: false);

    private void EnsureStatementDeclarations(StatementSyntax statement, bool precedingReady)
    {
        lock (_executionGate)
        {
            switch (statement)
            {
                case LocalDeclarationStatementSyntax local:
                    DeclareVariables(local.Declaration, precedingReady);
                    break;
                case UseDeclarationStatementSyntax { InBlockClause: null } resource:
                    DeclareVariables(resource.Declaration, precedingReady);
                    break;
                case PatternDeclarationAssignmentStatementSyntax pattern:
                    DeclarePattern(pattern);
                    break;
                case FunctionStatementSyntax function:
                    _ = BindFunction(function);
                    break;
                case TypeDeclarationStatementSyntax type:
                    DeclareLocalType(type);
                    break;
            }
        }
    }

    private void DeclareVariables(VariableDeclarationSyntax declaration, bool precedingReady)
    {
        var allowsDiscard = AllowsDiscard(declaration);
        foreach (var declarator in declaration.Declarators)
        {
            if (!allowsDiscard || !IsDiscardDeclarator(declarator))
                DeclareVariable(declarator, precedingReady);
        }
    }

    protected static bool AllowsDiscard(VariableDeclarationSyntax declaration)
        => declaration.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword ||
            declaration.Parent is UseDeclarationStatementSyntax;

    protected static bool IsDiscardDeclarator(VariableDeclaratorSyntax declarator)
        => !declarator.Identifier.IsMissing && declarator.Identifier.Text == "_";

    protected static bool IsCompleteLocalDeclarationType(TypeSymbol type)
        => !type.ContainsErrorType() && !IsIncompleteGenericLocalType(type);

    protected static bool ShouldUpgradeLocalDeclarationType(TypeSymbol existingType, TypeSymbol replacementType)
        => IsCompleteLocalDeclarationType(replacementType) && !IsCompleteLocalDeclarationType(existingType);

    protected static bool IsIncompleteGenericLocalType(TypeSymbol type)
    {
        if (type is not NamedTypeSymbol { Arity: > 0 } named)
            return false;
        if (named.IsUnboundGenericType)
            return true;

        var arguments = named.TypeArguments;
        return arguments.IsDefaultOrEmpty || arguments.Length < named.TypeParameters.Length;
    }
}
