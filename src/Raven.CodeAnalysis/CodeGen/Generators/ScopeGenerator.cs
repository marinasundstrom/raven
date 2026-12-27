using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class Scope(Generator parent, ImmutableArray<LocalSymbol> localsToDispose = default) : Generator(parent)
{
    private Dictionary<LocalSymbol, IILocal>? _locals;
    private ImmutableArray<LabelSymbol> _loopLabels;
    private ILLabel? _breakLabel;
    private ILLabel? _continueLabel;
    private ILLabel? _exceptionExit;

    public ImmutableArray<LocalSymbol> LocalsToDispose { get; } =
        localsToDispose.IsDefault ? ImmutableArray<LocalSymbol>.Empty : localsToDispose;

    public override void AddLocal(LocalSymbol localSymbol, IILocal builder)
    {
        _locals ??= new(SymbolEqualityComparer.Default);
        _locals.TryAdd(localSymbol, builder);
    }

    public override IILocal? GetLocal(LocalSymbol localSymbol)
        => _locals is not null && _locals.TryGetValue(localSymbol, out var local) ? local : base.GetLocal(localSymbol);

    public override IEnumerable<LocalSymbol> EnumerateLocalsToDispose()
        => LocalsToDispose.IsEmpty ? base.EnumerateLocalsToDispose() : EnumerateOwnedAndParentLocals();

    private IEnumerable<LocalSymbol> EnumerateOwnedAndParentLocals()
    {
        for (var i = LocalsToDispose.Length - 1; i >= 0; i--)
            yield return LocalsToDispose[i];

        foreach (var local in base.EnumerateLocalsToDispose())
            yield return local;
    }

    // Stacked labels all name the same loop and share its two destinations.
    public void SetLoopTargets(ILLabel breakLabel, ILLabel continueLabel, ImmutableArray<LabelSymbol> labels)
    {
        _breakLabel = breakLabel;
        _continueLabel = continueLabel;
        _loopLabels = labels;
    }

    public ILLabel? GetLoopTarget(LabelSymbol? target, bool isContinue)
    {
        if (target is not null && (_loopLabels.IsDefaultOrEmpty || !_loopLabels.Contains(target, SymbolEqualityComparer.Default)))
            return null;

        return isContinue ? _continueLabel : _breakLabel;
    }

    public void EnterExceptionRegion(ILLabel exit) => _exceptionExit = exit;

    public override ILLabel? ExceptionExitLabel => _exceptionExit ?? base.ExceptionExitLabel;

    internal Scope? ExceptionRegion
    {
        get
        {
            for (Generator? current = this; current is not null; current = current.Parent)
            {
                if (current is Scope { _exceptionExit: not null } region)
                    return region;
            }

            return null;
        }
    }
}
