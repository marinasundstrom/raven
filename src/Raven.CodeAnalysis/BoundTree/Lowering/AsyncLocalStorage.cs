using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AsyncLocalStorage(SynthesizedAsyncStateMachineTypeSymbol machine)
{
    private readonly record struct Slot(SourceFieldSymbol Field, bool Dispose);

    // Rewriting tracks declaration identity, even for same-named synthetic locals.
    private readonly Dictionary<LocalSymbol, Slot> _slots = new(ReferenceEqualityComparer.Instance);

    internal AsyncDisposalScopes Scopes { get; } = new();

    internal void Capture(BoundBlockStatement body)
    {
        var captures = AwaitCaptureWalker.Analyze(body, out var order, Scopes);
        if (order.IsEmpty)
            return;

        const string prefix = "<>local";
        var next = 0;
        foreach (var existing in machine.HoistedLocals)
        {
            var name = existing.Name;
            if (name.StartsWith(prefix, StringComparison.Ordinal) &&
                int.TryParse(name.AsSpan(prefix.Length), out var id) && id >= next)
                next = id + 1;
        }

        foreach (var local in order)
        {
            var type = machine.SubstituteAsyncMethodTypeParameters(local.Type ?? machine.Services.ErrorTypeSymbol);
            var dispose = captures[local];
            var field = machine.AddHoistedLocal($"{prefix}{next++}", type, dispose, local);
            _slots.Add(local, new Slot(field, dispose));
        }
    }

    internal SourceFieldSymbol? Find(LocalSymbol local) =>
        _slots.TryGetValue(local, out var slot) ? slot.Field : null;

    internal void AppendCleanup(AsyncCleanupLowering cleanup, List<BoundStatement> statements, int start)
    {
        if (_slots.Count == 0)
            return;

        for (var i = Scopes.Count - 1; i >= start; i--)
        {
            if (_slots.TryGetValue(Scopes.GetLocal(i), out var slot) && slot.Dispose)
                cleanup.AppendResource(statements, slot.Field);
        }
    }

    internal ImmutableArray<LocalSymbol> FilterLocalsToDispose(ImmutableArray<LocalSymbol> locals)
    {
        if (_slots.Count == 0 || locals.IsDefaultOrEmpty)
            return locals;

        for (var i = 0; i < locals.Length; i++)
        {
            if (!_slots.ContainsKey(locals[i]))
                continue;

            var remaining = ImmutableArray.CreateBuilder<LocalSymbol>(locals.Length - 1);
            remaining.AddRange(locals, i);
            for (var j = i + 1; j < locals.Length; j++)
            {
                if (!_slots.ContainsKey(locals[j]))
                    remaining.Add(locals[j]);
            }
            return remaining.DrainToImmutable();
        }
        return locals;
    }

    internal BoundFieldAssignmentExpression Assign(SourceFieldSymbol field, BoundExpression value) =>
        new(new BoundSelfExpression(machine), field, value, machine.Services.GetSpecialType(SpecialType.System_Unit),
            requiresReceiverAddress: machine.IsValueType);

    internal BoundStatement RewriteDeclaration(BoundTreeRewriter visitor, BoundLocalDeclarationStatement node)
    {
        var items = node.Declarators.ToImmutableArray();
        List<BoundStatement>? statements = null;
        var start = 0;
        for (var i = 0; i < items.Length; i++)
        {
            var item = items[i];
            var value = visitor.VisitExpression(item.Initializer) ?? item.Initializer;
            var field = Find(item.Local);
            if (field is null && ReferenceEquals(value, item.Initializer))
                continue;

            // Flush preceding declarations before emitting a field store or changed initializer.
            statements ??= new List<BoundStatement>();
            if (i > start)
                statements.Add(new BoundLocalDeclarationStatement(items.Slice(start, i - start), node.IsUsing));
            if (field is null)
            {
                var updated = new BoundVariableDeclarator(item.Local, value, item.FixedAddressInitializer, item.FixedPinnedLocal);
                statements.Add(new BoundLocalDeclarationStatement([updated], node.IsUsing));
            }
            else if (value is not null)
            {
                statements.Add(new BoundAssignmentStatement(Assign(field, value)));
            }
            start = i + 1;
        }

        if (statements is null)
            return node;
        if (start < items.Length)
            statements.Add(new BoundLocalDeclarationStatement(items.Slice(start, items.Length - start), node.IsUsing));
        return statements.Count == 1 ? statements[0] : new BoundBlockStatement(statements);
    }
}
