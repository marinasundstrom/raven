using System.Collections.Immutable;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly Dictionary<DelegateSignature, NamedTypeSymbol> _synthesizedDelegates = new();
    private int _synthesizedDelegateOrdinal;

    internal NamedTypeSymbol GetMethodReferenceDelegate(TypeConstructionServices services, MethodSymbol method)
    {
        var parameters = method.Parameters;
        var types = parameters.IsEmpty ? Array.Empty<TypeSymbol>() : new TypeSymbol[parameters.Length];
        RefKind[]? refKinds = null;
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            types[i] = parameter.Type;
            var kind = parameter.RefKind;
            if (kind != RefKind.None)
            {
                refKinds ??= new RefKind[parameters.Length];
                refKinds[i] = kind;
            }
        }

        var result = method.ReturnType;
        if (refKinds is null)
        {
            if (CreateFunctionTypeSymbol(services, types, result, applyRuntimeResultPolicy: true) is NamedTypeSymbol { TypeKind: TypeKind.Delegate } callable)
                return callable;

            refKinds = new RefKind[types.Length];
        }

        // These arrays are local to this method and are never mutated after publication.
        return GetOrAddSynthesizedDelegate(services, ImmutableCollectionsMarshal.AsImmutableArray(types),
            ImmutableCollectionsMarshal.AsImmutableArray(refKinds), result);
    }

    internal IEnumerable<NamedTypeSymbol> GetSynthesizedDelegateTypes() => _synthesizedDelegates.Values;

    private NamedTypeSymbol GetOrAddSynthesizedDelegate(TypeConstructionServices services,
        ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result)
    {
        if (services.UsesStructuralFunctions)
            return new StructuralFunctionTypeSymbol(parameters, refKinds, result,
                services.GetSpecialType(SpecialType.System_Object), services as SourceDeclarationServices);

        var signature = new DelegateSignature(parameters, refKinds, result);
        if (_synthesizedDelegates.TryGetValue(signature, out var existing))
            return existing;

        var name = $"<>f__Delegate{_synthesizedDelegateOrdinal++}";
        var synthesized = new SynthesizedDelegateTypeSymbol(services, name, parameters, refKinds, result, services.SourceGlobalNamespace);
        _synthesizedDelegates[signature] = synthesized;
        return synthesized;
    }

    // ImmutableArray equality compares backing arrays. Signature identity compares their elements.
    private readonly struct DelegateSignature : IEquatable<DelegateSignature>
    {
        private readonly ImmutableArray<TypeSymbol> _parameters;
        private readonly ImmutableArray<RefKind> _refKinds;
        private readonly TypeSymbol _result;
        private readonly int _hash;

        public DelegateSignature(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result)
        {
            _parameters = parameters;
            _refKinds = refKinds;
            _result = result;
            var hash = SymbolEqualityComparer.Default.GetHashCode(result);
            for (var i = 0; i < parameters.Length; i++)
                hash = HashCode.Combine(hash, SymbolEqualityComparer.Default.GetHashCode(parameters[i]), refKinds[i]);
            _hash = hash;
        }

        public bool Equals(DelegateSignature other)
        {
            if (_parameters.IsDefault || other._parameters.IsDefault)
                return _parameters.IsDefault && other._parameters.IsDefault;

            if (_parameters.Length != other._parameters.Length || !SymbolEqualityComparer.Default.Equals(_result, other._result))
                return false;

            for (var i = 0; i < _parameters.Length; i++)
            {
                if (_refKinds[i] != other._refKinds[i] || !SymbolEqualityComparer.Default.Equals(_parameters[i], other._parameters[i]))
                    return false;
            }

            return true;
        }

        public override bool Equals(object? obj) => obj is DelegateSignature other && Equals(other);
        public override int GetHashCode() => _hash;
        public static bool operator ==(DelegateSignature left, DelegateSignature right) => left.Equals(right);
        public static bool operator !=(DelegateSignature left, DelegateSignature right) => !left.Equals(right);
    }
}
