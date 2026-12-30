using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

// A yield can precede the visit that finishes its enclosing finally block.
internal sealed class IteratorFinallyFrame(IteratorFinallyFrame? parent)
{
    internal IteratorFinallyFrame? Parent { get; } = parent;
    internal BoundBlockStatement? FinallyBlock { get; set; }
}

internal readonly record struct IteratorPendingCleanup(BoundExpression Condition, IteratorFinallyFrame Frame);

internal static class IteratorDisposalLowering
{
    internal static BoundBlockStatement Build(List<IteratorPendingCleanup> pending, TypeSymbol machine,
        FieldSymbol state, TypeSymbol unit)
    {
        var statements = ImmutableArray.CreateBuilder<BoundStatement>(pending.Count + 2);
        foreach (var entry in pending)
        {
            BoundBlockStatement? cleanup = null;
            for (IteratorFinallyFrame? frame = entry.Frame; frame is not null; frame = frame.Parent)
            {
                if (frame.FinallyBlock is not { } block)
                    continue;

                // An outer finally must still run if an inner cleanup throws.
                cleanup = cleanup is null ? block : Protect(cleanup, block);
            }

            var finish = Finish(machine, state, unit);
            var exit = new BoundReturnStatement(null);
            var body = cleanup is null
                ? ImmutableArray.Create<BoundStatement>(finish, exit)
                : ImmutableArray.Create<BoundStatement>(finish, cleanup, exit);
            statements.Add(new BoundIfStatement(entry.Condition, new BoundBlockStatement(body)));
        }

        statements.Add(Finish(machine, state, unit));
        statements.Add(new BoundReturnStatement(null));
        return new BoundBlockStatement(statements.MoveToImmutable());
    }

    private static BoundAssignmentStatement Finish(TypeSymbol machine, FieldSymbol state, TypeSymbol unit) =>
        new(new BoundFieldAssignmentExpression(new BoundSelfExpression(machine), state,
            new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, -1, state.Type), unit));

    private static BoundBlockStatement Protect(BoundBlockStatement body, BoundBlockStatement cleanup) =>
        new(ImmutableArray.Create<BoundStatement>(new BoundTryStatement(body, [], cleanup)));

    internal static BoundBlockStatement BuildAsync(UseLoweringServices services, FieldSymbol state,
        FieldSymbol? combined, BoundBlockStatement? pending)
    {
        var release = ReleaseTokens(services, combined);
        var finish = IteratorHelperLowering.SetState(state, services.GetSpecialType(SpecialType.System_Unit), -1);
        var cleanup = new BoundBlockStatement(release is null
            ? ImmutableArray.Create<BoundStatement>(finish)
            : ImmutableArray.Create<BoundStatement>(release, finish));
        var body = pending ?? new BoundBlockStatement(ImmutableArray<BoundStatement>.Empty);
        return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(
            new BoundTryStatement(body, [], cleanup), new BoundReturnStatement(null)));
    }

    private static BoundIfStatement? ReleaseTokens(UseLoweringServices services, FieldSymbol? combined)
    {
        if (combined?.Type is not NamedTypeSymbol type)
            return null;

        foreach (var member in type.GetMembers("Dispose"))
        {
            if (member is not MethodSymbol { IsStatic: false, Parameters.Length: 0 } method)
                continue;

            var receiver = new BoundFieldAccess(combined);
            var call = new BoundInvocationExpression(method, ImmutableArray<BoundExpression>.Empty, receiver);
            return new BoundIfStatement(UseDeclarationLowering.HasResource(services, receiver),
                new BoundExpressionStatement(call));
        }

        return null;
    }
}
