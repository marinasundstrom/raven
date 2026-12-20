using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// A slot lasts for the whole body. A symbol binding can end earlier.
internal sealed class LinearBodyLocals
{
    private ImmutableArray<EmissionType>.Builder? _types;
    private Dictionary<LocalSymbol, int>? _slots;

    internal int Reserve(EmissionType type)
    {
        var types = _types ??= ImmutableArray.CreateBuilder<EmissionType>();
        var slot = types.Count;
        types.Add(type);
        return slot;
    }

    internal void Bind(LocalSymbol local, int slot)
    {
        // Lowering can give distinct temporaries the same name and no source location.
        var slots = _slots ??= new(ReferenceEqualityComparer.Instance);
        slots.Add(local, slot);
    }

    internal void Unbind(LocalSymbol local) => _slots?.Remove(local);

    internal bool TryGetSlot(LocalSymbol local, out int slot)
    {
        if (_slots is null)
        {
            slot = 0;
            return false;
        }
        return _slots.TryGetValue(local, out slot);
    }

    internal ImmutableArray<EmissionType> ToImmutable() => _types?.ToImmutable() ?? [];

    internal bool TryCompositionLocal(MethodSymbol source, BoundExpression? expression,
        EmissionCapabilities? capabilities, out EmissionType type)
    {
        type = default;
        if (capabilities?.AllowsImportedCompositionCalls != true || !source.IsStatic || source.IsGenericMethod)
            return false;

        while (expression is BoundConversionExpression { IsIdentity: true } conversion)
            expression = conversion.Expression;
        if (expression is BoundInvocationExpression call &&
            call.Method.ContainingAssembly is ImportedAssemblySymbol { ResolvedArtifact: not null } &&
            CallableSignature.TryCreate(call.Method, out var signature, capabilities) &&
            signature.ReturnType is { Composition: not null } result)
        {
            type = result with { CompositionProducer = call.Method };
            return true;
        }
        if (expression is BoundLocalAccess access && TryGetSlot(access.Local, out var index) &&
            _types?[index] is { CompositionProducer: not null } storage)
        {
            type = storage;
            return true;
        }
        return false;
    }
}
