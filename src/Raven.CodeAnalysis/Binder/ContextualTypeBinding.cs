using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct TargetTypeFrame(TypeSymbol? Type, SyntaxNode? Root, bool AppliesToDescendants)
{
    internal TypeSymbol? ForNode(SyntaxNode node) =>
        AppliesToDescendants || ReferenceEquals(Root, node) ? Type : null;
}

internal interface ContextualTypeServices
{
    Binder Scope { get; }
    TargetTypeFrame? CurrentTarget { get; }
    TypeSymbol? ReturnTarget { get; }
    NamedTypeSymbol? ConstructorType(TypeSyntax syntax);
}

internal static class ContextualTypeBinding
{
    internal static ExpressionSyntax Ungroup(ExpressionSyntax syntax)
    {
        while (syntax is ParenthesizedExpressionSyntax group)
            syntax = group.Expression;
        return syntax;
    }

    internal static TypeSymbol? Expected(ContextualTypeServices host, SyntaxNode node)
    {
        var parent = node.Parent;
        if (parent is InvocationExpressionSyntax invocation && ReferenceEquals(invocation.Expression, node) &&
            Expected(host, invocation) is { } target)
            return target;

        if (parent is ArgumentSyntax argument && ReferenceEquals(argument.Expression, node) &&
            node is ExpressionSyntax expression && InvocationArgumentBinding.CaseName(Ungroup(expression)) is not null &&
            argument.Parent is ArgumentListSyntax list && list.Parent is InvocationExpressionSyntax { Expression: TypeSyntax type } &&
            ConstructorArgument(host, type, list.Arguments, argument) is { } parameter)
            return parameter;

        if (parent is ReturnStatementSyntax or ArrowExpressionClauseSyntax or FunctionExpressionSyntax &&
            host.ReturnTarget is { } result)
            return result;

        if (parent is InfixOperatorExpressionSyntax binary &&
            binary.OperatorToken.Kind is SyntaxKind.EqualsEqualsToken or SyntaxKind.NotEqualsToken &&
            node is ExpressionSyntax operand && BinaryExpressionBinding.NeedsTarget(Ungroup(operand)))
        {
            var other = ReferenceEquals(binary.Left, node) ? binary.Right : binary.Left;
            // Two leading dots cannot give each other a target.
            if (BinaryExpressionBinding.NeedsTarget(Ungroup(other)))
                return null;
            return host.Scope.BindExpression(other).Type is { TypeKind: not TypeKind.Error } typeOfOther ? typeOfOther : null;
        }

        for (Binder? scope = host.Scope; scope is not null; scope = scope.ParentBinder)
        {
            if (scope is ContextualTypeServices { CurrentTarget: { } frame })
                return frame.ForNode(node);
        }

        return null;
    }

    private static TypeSymbol? ConstructorArgument(ContextualTypeServices host, TypeSyntax syntax,
        SeparatedSyntaxList<ArgumentSyntax> arguments, ArgumentSyntax argument)
    {
        var scope = host.Scope;
        using var probe = scope.Diagnostics.CreateNonReportingScope();
        if (host.ConstructorType(syntax) is not { } type)
            return null;

        var index = -1;
        var count = arguments.Count;
        var needsMapping = false;
        for (var i = 0; i < count; i++)
        {
            var current = arguments[i];
            if (ReferenceEquals(current, argument))
                index = i;
            if (current.NameColon is not null || current.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken)
                needsMapping = true;
        }

        if (index < 0)
            return null;

        var constructors = ConstructorCandidateLookup.ForBinding(scope, type.Constructors);
        var placeholders = needsMapping ? Placeholders(scope, arguments) : null;
        TypeSymbol? common = null;
        foreach (var constructor in constructors)
        {
            if (placeholders is null
                ? !OverloadArgumentMapper.SupportsArgumentCount(constructor.Parameters, count)
                : !OverloadArgumentMapper.Accepts(constructor, null, placeholders))
                continue;

            var position = InvocationTargetHints.Index(constructor, argument, index, null, null);
            if (position < 0)
                continue;
            var target = InvocationTargetHints.Target(constructor, position, argument, count, null, null);
            if (common is not null && !SymbolEqualityComparer.Default.Equals(common, target))
                return null;
            common = target;
        }

        return common;
    }

    private static BoundArgument[] Placeholders(Binder scope, SeparatedSyntaxList<ArgumentSyntax> arguments)
    {
        var placeholder = scope.Compilation.BoundNodeFactory.NullLiteral();
        var result = new BoundArgument[arguments.Count];
        for (var i = 0; i < result.Length; i++)
        {
            var syntax = arguments[i];
            result[i] = new BoundArgument(placeholder, RefKind.None, syntax.NameColon?.Name.Identifier.ValueText,
                syntax, syntax.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken);
        }

        return result;
    }
}
