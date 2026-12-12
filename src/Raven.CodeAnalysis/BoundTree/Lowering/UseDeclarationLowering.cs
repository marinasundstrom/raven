using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface UseLoweringServices : UseDisposalServices, BinaryOperatorServices, BoundNodeTypeProvider
{
}

internal enum UseDisposalMode
{
    Synchronous,
    Await,
    Blocking
}

internal readonly record struct UseScope(ImmutableArray<BoundStatement> Statements, ImmutableArray<LocalSymbol> LocalsToDispose);

internal readonly struct UseDeclarationLowering(UseLoweringServices services, UseDisposalMode mode)
{
    internal UseScope Rewrite(ImmutableArray<BoundStatement> statements, ImmutableArray<LocalSymbol> locals)
    {
        if (statements.IsDefaultOrEmpty)
            return new UseScope(statements, locals);

        // Walk backwards so each ordinary statement is copied into just one scope.
        var end = statements.Length;
        var suffix = ImmutableArray<BoundStatement>.Empty;
        HashSet<LocalSymbol>? handled = null;
        for (var i = end - 1; i >= 0; i--)
        {
            if (statements[i] is not BoundLocalDeclarationStatement { IsUsing: true } declaration)
                continue;

            var items = declaration.Declarators.ToImmutableArray();
            if (items.IsEmpty)
                continue;

            suffix = Segment(statements, i + 1, end, suffix);
            end = i;
            for (var j = items.Length - 1; j >= 0; j--)
            {
                var item = items[j];
                if (!locals.IsDefaultOrEmpty)
                {
                    handled ??= mode == UseDisposalMode.Await
                        ? new HashSet<LocalSymbol>(ReferenceEqualityComparer.Instance)
                        : new HashSet<LocalSymbol>(SymbolEqualityComparer.Default);
                    handled.Add(item.Local);
                }

                // Each acquisition starts its own lifetime, even within a declaration.
                var cleanup = Cleanup(item);
                var body = new BoundBlockStatement(suffix);
                var exit = new BoundBlockStatement(cleanup is null
                    ? ImmutableArray<BoundStatement>.Empty : ImmutableArray.Create(cleanup));
                var kind = mode == UseDisposalMode.Await ? BoundTryStatementKind.UsingLifetime : BoundTryStatementKind.UserAuthored;
                suffix = ImmutableArray.Create<BoundStatement>(
                    new BoundLocalDeclarationStatement(ImmutableArray.Create(item)),
                    new BoundTryStatement(body, ImmutableArray<BoundCatchClause>.Empty, exit, kind));
            }
        }

        if (end == statements.Length)
            return new UseScope(statements, locals);

        var result = Segment(statements, 0, end, suffix);
        if (handled is null)
            return new UseScope(result, locals);

        var remaining = ImmutableArray.CreateBuilder<LocalSymbol>(locals.Length);
        foreach (var local in locals)
        {
            if (!handled.Contains(local))
                remaining.Add(local);
        }

        return new UseScope(result, remaining.ToImmutable());
    }

    private static ImmutableArray<BoundStatement> Segment(ImmutableArray<BoundStatement> items,
        int start, int end, ImmutableArray<BoundStatement> suffix)
    {
        if (start == end)
            return suffix;

        var result = ImmutableArray.CreateBuilder<BoundStatement>(end - start + suffix.Length);
        for (var i = start; i < end; i++)
            result.Add(items[i]);
        result.AddRange(suffix);
        return result.MoveToImmutable();
    }

    internal BoundStatement? Cleanup(BoundVariableDeclarator item)
    {
        if (item.FixedPinnedLocal is { } pinned)
            return new BoundAssignmentStatement(new BoundLocalAssignmentExpression(pinned, new BoundLocalAccess(pinned),
                new BoundDefaultValueExpression(pinned.Type), services.UnitTypeSymbol));

        var local = item.Local;
        var type = local.Type;
        if (type is null || type.TypeKind == TypeKind.Error ||
            !UseDisposalUtilities.TryResolveUseDisposeMethod(services, type, mode != UseDisposalMode.Synchronous,
                out var method, out var useAwait) || method is null)
            return null;

        var receiver = new BoundLocalAccess(local);
        var call = new BoundExpressionStatement(mode == UseDisposalMode.Blocking
            ? UseDisposalUtilities.CreateBlockingDisposeInvocationExpression(services, receiver, method, useAwait)
            : UseDisposalUtilities.CreateDisposeInvocationExpression(services, receiver, method, useAwait));
        if (!type.IsReferenceType && type.TypeKind != TypeKind.Null)
            return call;

        BoundExpression condition;
        if (BoundBinaryOperator.TryLookup(services, SyntaxKind.NotEqualsToken, type, type, out var notEquals))
        {
            var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, type);
            condition = new BoundBinaryExpression(receiver, notEquals, literal);
        }
        else
        {
            UseDisposalServices types = services;
            var boolean = types.GetSpecialType(SpecialType.System_Boolean);
            if (boolean.TypeKind == TypeKind.Error || types.GetSpecialType(SpecialType.System_Object).TypeKind == TypeKind.Error)
                return call;

            var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, services.NullTypeSymbol);
            condition = new BoundIsPatternExpression(receiver, new BoundNotPattern(new BoundConstantPattern(literal)), boolean);
        }
        return new BoundIfStatement(condition, new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(call)));
    }
}
