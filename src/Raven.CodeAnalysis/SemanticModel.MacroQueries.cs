using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    internal (TypeSymbol? Type, ImmutableArray<Diagnostic> Diagnostics) BindMacroArgument(ExpressionSyntax expression)
    {
        ValidateSyntaxNode(expression, nameof(expression));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);
        if (expression.Parent?.Parent is MacroClauseSyntax { Parent: MethodDeclarationSyntax method })
        {
            // Validate against the authored signatures, before clause replacements
            // contribute effective members to the emitting compilation.
            EnsureDeclarations();
            var scope = GetBinder(method);
            var header = new BlockBinder(scope.ContainingSymbol ?? scope.Compilation.Assembly, scope);
            var bound = header.BindExpression(expression);
            return (bound.Type, [.. header.Diagnostics.AsEnumerable()]);
        }

        return (GetBinder(expression).BindExpression(expression).Type, []);
    }

    internal TypeSymbol? GetMacroArgumentType(ExpressionSyntax expression)
    {
        ValidateSyntaxNode(expression, nameof(expression));

        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);
        var binder = GetBinder(expression);
        return binder.BindExpression(expression).Type;
    }

    internal TypeSymbol? GetMacroFragmentExpressionType(
        SyntaxNode invocation,
        ExpressionSyntax expression)
    {
        using var semanticQueryBinding = EnterSemanticQueryBinding();

        if (LookupMacroFragmentValue(invocation, expression) is { } visibleSymbol)
        {
            return visibleSymbol switch
            {
                LocalSymbol local => local.Type,
                ParameterSymbol parameter => parameter.Type,
                FieldSymbol field => field.Type,
                PropertySymbol property => property.Type,
                EventSymbol @event => @event.Type,
                _ => null,
            };
        }

        return BindMacroFragmentExpression(invocation, expression).Type;
    }

    internal TypeInfo GetMacroFragmentTypeInfo(
        SyntaxNode invocation,
        ExpressionSyntax expression)
    {
        var type = GetMacroFragmentExpressionType(invocation, expression);
        return new TypeInfo(type, type);
    }

    internal SymbolInfo GetMacroFragmentSymbolInfo(
        SyntaxNode invocation,
        ExpressionSyntax expression)
    {
        using var semanticQueryBinding = EnterSemanticQueryBinding();

        if (LookupMacroFragmentValue(invocation, expression) is { } visibleSymbol)
        {
            return new SymbolInfo(visibleSymbol);
        }

        return BindMacroFragmentExpression(invocation, expression).GetSymbolInfo();
    }

    private Symbol? LookupMacroFragmentValue(SyntaxNode invocation, ExpressionSyntax expression)
        => expression is IdentifierNameSyntax identifier
            ? TryLookupVisibleValueSymbol(invocation, identifier.Identifier.ValueText, allowBindingFallback: true)
            : null;

    private BoundExpression BindMacroFragmentExpression(SyntaxNode invocation, ExpressionSyntax expression)
    {
        var parent = GetBinder(invocation);
        // Parsed syntax has no caller ancestry. Give its nested identifiers
        // the same invocation scope as fragments queried by editor tooling.
        var symbols = MacroFragmentBinder.CreateVisibleSymbols(GetVisibleValueSymbols(invocation, allowBindingFallback: true));
        var binder = new MacroFragmentBinder(parent, [], symbols, SyntaxTree);
        return binder.BindExpression(expression);
    }
}
