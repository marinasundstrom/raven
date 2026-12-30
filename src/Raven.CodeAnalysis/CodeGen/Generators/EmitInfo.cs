using System;

namespace Raven.CodeAnalysis.CodeGen;

enum EmitValueKind
{
    None,
    Value,
    Address
}

readonly struct EmitInfo : IEquatable<EmitInfo>
{
    public EmitValueKind Kind { get; }
    public Symbol? Symbol { get; }
    public IILocal? Local { get; }
    public bool WasCaptured { get; }
    public bool WasSpilledToLocal { get; }

    public bool HasValueOnStack => Kind != EmitValueKind.None;
    public bool IsAddress => Kind == EmitValueKind.Address;

    private EmitInfo(EmitValueKind kind, Symbol? symbol, IILocal? local, bool wasCaptured, bool wasSpilledToLocal)
    {
        Kind = kind;
        Symbol = symbol;
        Local = local;
        WasCaptured = wasCaptured;
        WasSpilledToLocal = wasSpilledToLocal;
    }

    public static EmitInfo None => new(EmitValueKind.None, symbol: null, local: null, wasCaptured: false, wasSpilledToLocal: false);

    public static EmitInfo ForValue(Symbol? symbol = null, IILocal? local = null, bool wasCaptured = false)
        => new(EmitValueKind.Value, symbol, local, wasCaptured, wasSpilledToLocal: false);

    public static EmitInfo ForAddress(
        Symbol? symbol = null,
        IILocal? local = null,
        bool wasCaptured = false,
        bool wasSpilledToLocal = false)
        => new(EmitValueKind.Address, symbol, local, wasCaptured, wasSpilledToLocal);

    public bool Equals(EmitInfo other) => Kind == other.Kind &&
        object.Equals(Symbol, other.Symbol) && object.Equals(Local, other.Local) &&
        WasCaptured == other.WasCaptured && WasSpilledToLocal == other.WasSpilledToLocal;

    public override bool Equals(object? obj) => obj is EmitInfo other && Equals(other);

    public override int GetHashCode() => HashCode.Combine(Kind, (object?)Symbol, (object?)Local, WasCaptured, WasSpilledToLocal);

    public static bool operator ==(EmitInfo left, EmitInfo right) => left.Equals(right);

    public static bool operator !=(EmitInfo left, EmitInfo right) => !left.Equals(right);
}
