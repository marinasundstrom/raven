using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct ResolvedReceiver(Symbol? Symbol, TypeSymbol? Type);

internal readonly record struct CompletionReceiver(SemanticModel Model, Binder Scope,
    SyntaxNode Context, ImmutableArray<Symbol> FragmentLocals, bool IsFragment)
{
    private bool Owns(SyntaxNode node) => ReferenceEquals(node.SyntaxTree, Model.SyntaxTree);

    private Binder BinderFor(SyntaxNode node) => Owns(node) ? Model.GetBinder(node) : Scope;

    internal TypeSymbol? ContextualType(ExpressionSyntax expression)
        => Owns(expression) ? Model.GetTypeInfo(expression).Type : null;

    internal Symbol? PreferredSymbol(SyntaxNode node)
    {
        if (!Owns(node))
            return null;

        try
        {
            return Model.TryGetSymbolInfo(node, out var info) ? info.Symbol : null;
        }
        catch
        {
            // Incomplete snapshots can still supply names through the enclosing binder.
            return null;
        }
    }

    internal TypeSymbol? ExpressionType(ExpressionSyntax expression)
        => SymbolTypeFacts.GetTypeFromSymbol(PreferredSymbol(expression)?.UnderlyingSymbol) ?? ContextualType(expression);

    internal Symbol? LookupValue(IdentifierNameSyntax identifier)
    {
        var name = identifier.Identifier.ValueText;
        if (string.IsNullOrWhiteSpace(name))
            return null;

        foreach (var local in FragmentLocals)
        {
            if (local.Name == name)
                return local;
        }

        // The semantic model owns visibility, including pattern and loop locals.
        var contextNode = Owns(identifier) ? identifier : Context;
        if (Model.TryLookupVisibleValueSymbol(contextNode, name, IsFragment) is { } visible)
            return visible;

        Symbol? first = null;
        foreach (var candidate in Scope.LookupAvailableSymbols())
        {
            if (candidate.Name != name)
                continue;
            if (candidate is LocalSymbol or ParameterSymbol or FieldSymbol or PropertySymbol or EventSymbol)
                return candidate;
            first ??= candidate;
        }

        if (first is not null)
            return first;

        var binder = BinderFor(identifier);
        return binder.LookupSymbol(name) ?? binder.LookupSymbols(name).FirstOrDefault();
    }

    internal ResolvedReceiver Resolve(ExpressionSyntax expression)
    {
        var symbol = PreferredSymbol(expression)?.UnderlyingSymbol;
        if (expression is InvocationExpressionSyntax && symbol is MethodSymbol method)
            return new(method, method.ReturnType);

        if (expression is IdentifierNameSyntax identifier && symbol is null or { Kind: SymbolKind.Error or SymbolKind.ErrorType })
            symbol = LookupValue(identifier);

        if (expression is NameOfExpressionSyntax && ContextualType(expression) is { TypeKind: not TypeKind.Error } text)
            return new(symbol, text);

        if (SymbolTypeFacts.GetTypeFromSymbol(symbol) is { TypeKind: not TypeKind.Error } declared)
            return new(symbol, declared);

        if (expression is PostfixOperatorExpressionSyntax { Kind: SyntaxKind.SuppressNullableWarningExpression } suppression &&
            SuppressedType(suppression) is { } unwrapped)
            return new(symbol, unwrapped);

        if (BinderFor(expression).BindSymbol(expression).Symbol?.UnderlyingSymbol is { } bound)
        {
            symbol = bound;
            if (SymbolTypeFacts.GetTypeFromSymbol(bound) is { TypeKind: not TypeKind.Error } type)
                return new(bound, type);
        }

        return new(symbol, ContextualType(expression));
    }

    private TypeSymbol? SuppressedType(PostfixOperatorExpressionSyntax suppression)
    {
        if (!Owns(suppression))
            return null;

        // Carrier unwrap can expose a completely different set of members.
        if (Model.GetTypeInfo(suppression).Type is { TypeKind: not TypeKind.Error } unwrapped)
            return unwrapped;

        if (suppression.Expression is DefaultExpressionSyntax &&
            DefaultTarget(suppression) is { TypeKind: not TypeKind.Error } target)
            return target.GetDefaultValueType().GetNonNullableType();

        var info = Model.GetTypeInfo(suppression.Expression);
        var operand = info.Type ?? info.ConvertedType;
        return operand is { TypeKind: not TypeKind.Error } ? operand.GetNonNullableType() : null;
    }

    private TypeSymbol? DefaultTarget(PostfixOperatorExpressionSyntax suppression)
    {
        if (suppression.Parent is not MemberAccessExpressionSyntax access || access.Expression.Span != suppression.Span)
            return null;

        var returned = access.Parent switch
        {
            ReturnStatementSyntax statement => statement.Expression,
            ReturnExpressionSyntax expression => expression.Expression,
            _ => null
        };
        if (returned is null || returned.Span != access.Span)
            return null;

        foreach (var ancestor in access.Ancestors())
        {
            if (ancestor is BaseMethodDeclarationSyntax or FunctionStatementSyntax or AccessorDeclarationSyntax &&
                Model.GetDeclaredSymbol(ancestor) is MethodSymbol owner)
                return owner.ReturnType;
        }

        return null;
    }
}
