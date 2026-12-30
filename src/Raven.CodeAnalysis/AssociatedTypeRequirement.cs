using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

/// <summary>A type-valued requirement identified by its declaring interface and member name.</summary>
public sealed record AssociatedTypeRequirement(NamedTypeSymbol DeclaringInterface, string Name)
{
    /// <summary>Returns the associated member names of an interface in declaration order.</summary>
    public static ImmutableArray<string> GetNames(NamedTypeSymbol contract)
        => contract.TypeKind == TypeKind.Interface
            ? AssociatedTypeBinding.DeclarationNames((NamedTypeSymbol)contract.OriginalDefinition)
            : [];
}

/// <summary>The selected interface conformance and its type argument, which may still be open.</summary>
public sealed record AssociatedTypeProjectionInfo(TypeSymbol Receiver, AssociatedTypeRequirement Requirement,
    NamedTypeSymbol Conformance, TypeSymbol BoundType);
