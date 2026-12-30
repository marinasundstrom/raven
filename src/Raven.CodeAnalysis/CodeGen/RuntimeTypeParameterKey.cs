using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal readonly struct RuntimeTypeParameterKey : IEquatable<RuntimeTypeParameterKey>
{
    private RuntimeTypeParameterKey(
        TypeParameterOwnerKind ownerKind,
        int ordinal,
        string? methodOwnerIdentity,
        string? typeOwnerIdentity)
    {
        OwnerKind = ownerKind;
        Ordinal = ordinal;
        MethodOwnerIdentity = methodOwnerIdentity;
        TypeOwnerIdentity = typeOwnerIdentity;
    }

    public TypeParameterOwnerKind OwnerKind { get; }
    public int Ordinal { get; }
    public string? MethodOwnerIdentity { get; }
    public string? TypeOwnerIdentity { get; }

    public static RuntimeTypeParameterKey Create(TypeParameterSymbol parameter)
    {
        var normalized = (TypeParameterSymbol)(parameter.OriginalDefinition ?? parameter);
        return normalized.OwnerKind switch
        {
            TypeParameterOwnerKind.Method => new RuntimeTypeParameterKey(
                normalized.OwnerKind,
                normalized.Ordinal,
                GetMethodOwnerIdentity(NormalizeMethodOwner(normalized.DeclaringMethodParameterOwner)),
                null),
            TypeParameterOwnerKind.Type => new RuntimeTypeParameterKey(
                normalized.OwnerKind,
                normalized.Ordinal,
                null,
                GetTypeOwnerIdentity(NormalizeTypeOwner(normalized.DeclaringTypeParameterOwner))),
            _ => new RuntimeTypeParameterKey(normalized.OwnerKind, normalized.Ordinal, null, null),
        };
    }

    public bool Equals(RuntimeTypeParameterKey other)
    {
        return OwnerKind == other.OwnerKind &&
               Ordinal == other.Ordinal &&
               string.Equals(MethodOwnerIdentity, other.MethodOwnerIdentity, StringComparison.Ordinal) &&
               string.Equals(TypeOwnerIdentity, other.TypeOwnerIdentity, StringComparison.Ordinal);
    }

    public override bool Equals(object? obj)
        => obj is RuntimeTypeParameterKey other && Equals(other);

    public static bool operator ==(RuntimeTypeParameterKey left, RuntimeTypeParameterKey right) => left.Equals(right);

    public static bool operator !=(RuntimeTypeParameterKey left, RuntimeTypeParameterKey right) => !left.Equals(right);

    public override int GetHashCode()
        => HashCode.Combine(
            (int)OwnerKind,
            Ordinal,
            MethodOwnerIdentity is { } methodIdentity ? StringComparer.Ordinal.GetHashCode(methodIdentity) : 0,
            TypeOwnerIdentity is { } typeIdentity ? StringComparer.Ordinal.GetHashCode(typeIdentity) : 0);

    internal static MethodSymbol? NormalizeMethodOwner(MethodSymbol? method)
    {
        if (method is not { } current)
            return null;

        while (current.UnderlyingSymbol is MethodSymbol underlying &&
               !ReferenceEquals(underlying, current))
        {
            current = underlying;
        }

        if (current is ConstructedMethodSymbol constructed)
            current = constructed.Definition;

        return (MethodSymbol?)(current.OriginalDefinition ?? current);
    }

    internal static string? GetMethodOwnerIdentity(MethodSymbol? method)
    {
        if (method is null)
            return null;

        var containingType = method.ContainingType?.ToFullyQualifiedMetadataName() ?? "<global>";
        return $"{containingType}::{method.MetadataName}/{method.Arity}/{method.Parameters.Length}";
    }

    internal static NamedTypeSymbol? NormalizeTypeOwner(NamedTypeSymbol? type)
    {
        if (type is not { } current)
            return null;

        while (current.UnderlyingSymbol is NamedTypeSymbol underlying &&
               !ReferenceEquals(underlying, current))
        {
            current = underlying;
        }

        if (current is IConstructedTypeSubstitutionInfo constructed)
            return constructed.DefinitionForSubstitution;

        return (NamedTypeSymbol?)(current.OriginalDefinition ?? current);
    }

    internal static string? GetTypeOwnerIdentity(NamedTypeSymbol? type)
    {
        return type?.ToFullyQualifiedMetadataName();
    }
}

