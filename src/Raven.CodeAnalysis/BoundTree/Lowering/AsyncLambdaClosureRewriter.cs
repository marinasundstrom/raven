using System;
using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal sealed class AsyncLambdaClosureRewriter : BoundTreeRewriter
{
    private readonly SynthesizedAsyncStateMachineTypeSymbol _machine;
    private readonly FieldSymbol _closureField;
    private readonly bool _hasCaptures;
    private readonly Dictionary<string, LocalSymbol>? _locals;
    private Dictionary<string, SourceFieldSymbol>? _hoists;

    internal AsyncLambdaClosureRewriter(SynthesizedAsyncStateMachineTypeSymbol machine, FieldSymbol closureField)
    {
        _machine = machine ?? throw new ArgumentNullException(nameof(machine));
        _closureField = closureField ?? throw new ArgumentNullException(nameof(closureField));

        if (machine.AsyncMethod is SourceLambdaSymbol { HasCaptures: true } lambda)
        {
            _hasCaptures = true;
            foreach (var capture in lambda.CapturedVariables)
            {
                if (capture is LocalSymbol local)
                    (_locals ??= new(StringComparer.Ordinal))[local.Name] = local;
            }
        }
    }

    internal BoundBlockStatement Rewrite(BoundBlockStatement body)
    {
        ArgumentNullException.ThrowIfNull(body);
        return (BoundBlockStatement)VisitBlockStatement(body)!;
    }

    public override BoundNode DefaultVisit(BoundNode boundNode) => boundNode;

    public override BoundNode VisitSelfExpression(BoundSelfExpression node) =>
        _hasCaptures && SymbolEqualityComparer.Default.Equals(node.Type, _closureField.Type) &&
        !SymbolEqualityComparer.Default.Equals(node.Type, _machine) ? Closure() : node;

    public override BoundNode? VisitFieldAccess(BoundFieldAccess node) =>
        RewriteField(node.Receiver, node.Field, node.Reason) ?? base.VisitFieldAccess(node);

    public override BoundNode? VisitMemberAccessExpression(BoundMemberAccessExpression node) =>
        node.Member is FieldSymbol field
            ? RewriteField(node.Receiver, field, node.Reason) ?? base.VisitMemberAccessExpression(node)
            : base.VisitMemberAccessExpression(node);

    private BoundMemberAccessExpression Closure() => new(new BoundSelfExpression(_machine), _closureField);

    private BoundExpression? RewriteField(BoundExpression? receiver, FieldSymbol field, BoundExpressionReason reason)
    {
        // Only implicit and self accesses can refer to this lambda's captured storage.
        if (receiver is not (null or BoundSelfExpression) || field.IsStatic)
            return null;

        var owner = field.ContainingType;
        if (_hasCaptures && SymbolEqualityComparer.Default.Equals(owner, _closureField.Type))
            return new BoundMemberAccessExpression(Closure(), field, reason);

        var name = field.Name;
        var length = CaptureNameLength(name);
        if (length == 0)
            return null;

        if (_hasCaptures && owner is not null && owner.Name.StartsWith("<>c__DisplayClass", StringComparison.Ordinal))
            return new BoundMemberAccessExpression(Closure(), field, reason);

        var hoists = _hoists ??= new(StringComparer.Ordinal);
        if (!hoists.TryGetValue(name, out var hoisted))
        {
            LocalSymbol? local = null;
            _locals?.TryGetValue(name.Substring(1, length), out local);
            if (local is null || !_machine.TryGetHoistedLocalField(local, out hoisted))
            {
                var type = local?.Type ?? field.Type;
                hoisted = _machine.AddHoistedLocal($"<>local{_machine.HoistedLocals.Length}", type, requiresDispose: false, local);
            }
            hoists.Add(name, hoisted);
        }

        return new BoundMemberAccessExpression(new BoundSelfExpression(_machine), hoisted, reason);
    }

    // TypeGenerator emits <name>__ordinal for locals and parameters. A backing
    // field such as <Value>k__BackingField must never become a captured local.
    private static int CaptureNameLength(string name)
    {
        if (name.Length < 6 || name[0] != '<')
            return 0;

        var end = name.IndexOf('>');
        if (end < 2 || end + 3 >= name.Length || name[end + 1] != '_' || name[end + 2] != '_')
            return 0;

        for (var i = end + 3; i < name.Length; i++)
        {
            if (!char.IsAsciiDigit(name[i]))
                return 0;
        }
        return end - 1;
    }
}
