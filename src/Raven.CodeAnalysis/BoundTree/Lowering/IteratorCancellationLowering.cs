using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class IteratorCancellationLowering
{
    internal static BoundIfStatement Create(BinaryOperatorServices services, FieldSymbol original,
        FieldSymbol effective, FieldSymbol? combined, ParameterSymbol parameter)
    {
        var unit = services.GetSpecialType(SpecialType.System_Unit);
        var originalToken = new BoundFieldAccess(original);
        var suppliedToken = new BoundParameterAccess(parameter);
        var tokenType = originalToken.Type!;
        var suppliedType = suppliedToken.Type!;
        var empty = new BoundDefaultValueExpression(tokenType);
        var originalEquals = FindEquals(tokenType, tokenType);
        var suppliedEquals = ReferenceEquals(tokenType, suppliedType) ? originalEquals : FindEquals(suppliedType, tokenType);

        var useOriginal = Assign(effective, originalToken, unit);
        var useSupplied = Assign(effective, suppliedToken, unit);
        var linked = TryLink(combined, effective, originalToken, suppliedToken, unit);

        return new BoundIfStatement(Equal(services, originalEquals, originalToken, empty), useSupplied,
            new BoundIfStatement(Equal(services, suppliedEquals, suppliedToken, empty), useOriginal,
                new BoundIfStatement(Equal(services, suppliedEquals, suppliedToken, originalToken), useOriginal,
                    linked ?? useOriginal)));
    }

    private static BoundStatement? TryLink(FieldSymbol? combined, FieldSymbol effective,
        BoundFieldAccess original, BoundParameterAccess supplied, TypeSymbol unit)
    {
        if (combined?.Type is not NamedTypeSymbol source)
            return null;

        var factory = FindFactory(source, original.Type!, supplied.Type!);
        if (factory is null)
            return null;

        foreach (var member in source.GetMembers("Token"))
        {
            if (member is not PropertySymbol { IsStatic: false } property ||
                !SymbolEqualityComparer.Default.Equals(property.Type, original.Type) ||
                property.GetMethod is not { } getter)
                continue;

            var create = new BoundInvocationExpression(factory, ImmutableArray.Create<BoundExpression>(original, supplied));
            var read = new BoundInvocationExpression(getter, ImmutableArray<BoundExpression>.Empty, new BoundFieldAccess(combined));
            return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(
                Assign(combined, create, unit), Assign(effective, read, unit)));
        }

        return null;
    }

    private static MethodSymbol? FindFactory(NamedTypeSymbol source, TypeSymbol original, TypeSymbol supplied)
    {
        foreach (var member in source.GetMembers("CreateLinkedTokenSource"))
        {
            if (member is MethodSymbol { IsStatic: true, Parameters: [var first, var second] } method &&
                SymbolEqualityComparer.Default.Equals(first.Type, original) &&
                SymbolEqualityComparer.Default.Equals(second.Type, supplied))
                return method;
        }

        return null;
    }

    private static MethodSymbol? FindEquals(TypeSymbol receiver, TypeSymbol argument)
    {
        if (receiver is NamedTypeSymbol named)
        {
            foreach (var member in named.GetMembers("Equals"))
            {
                if (member is MethodSymbol { IsStatic: false, Parameters: [var parameter] } method &&
                    SymbolEqualityComparer.Default.Equals(parameter.Type, argument) &&
                    method.ReturnType.SpecialType == SpecialType.System_Boolean)
                    return method;
            }
        }

        return null;
    }

    private static BoundExpression Equal(BinaryOperatorServices services, MethodSymbol? method,
        BoundExpression left, BoundExpression right)
    {
        if (method is not null)
            return new BoundInvocationExpression(method, ImmutableArray.Create(right), left);

        if (BoundBinaryOperator.TryLookup(services, SyntaxKind.EqualsEqualsToken, left.Type!, right.Type!, out var op))
            return new BoundBinaryExpression(left, op, right);

        throw new InvalidOperationException("Iterator lowering requires operator 'EqualsEqualsToken'.");
    }

    private static BoundAssignmentStatement Assign(FieldSymbol target, BoundExpression value, TypeSymbol unit) =>
        new(new BoundFieldAssignmentExpression(null, target, value, unit));
}
