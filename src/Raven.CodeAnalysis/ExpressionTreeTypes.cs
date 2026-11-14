using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class ExpressionTreeTypes
{
    internal static bool TryGetDelegateType(TypeSymbol typeInput, [NotNullWhen(true)] out NamedTypeSymbol? delegateType)
    {
        delegateType = null;
        var type = Unwrap(typeInput);
        if (type is not NamedTypeSymbol named)
            return false;

        if (!IsExpressionTreeType(named) || named.TypeArguments.Length != 1)
            return false;

        if (Unalias(named.TypeArguments[0]) is not NamedTypeSymbol candidate)
            return false;

        if (candidate.TypeKind != TypeKind.Delegate)
            return false;

        delegateType = candidate;
        return true;
    }

    internal static bool IsExpressionTreeType(TypeSymbol typeInput)
    {
        if (Unwrap(typeInput) is not NamedTypeSymbol named)
            return false;

        var definition = named.OriginalDefinition as NamedTypeSymbol ?? named;
        return definition.Arity == 1 && definition.MetadataName == "Expression`1" &&
            definition.ContainingType is null && IsExpressionNamespace(definition.ContainingNamespace);
    }

    internal static bool TryUnwrapCallableDelegate(TypeSymbol typeInput, [NotNullWhen(true)] out NamedTypeSymbol? delegateType)
    {
        var type = Unwrap(typeInput);
        if (type is NamedTypeSymbol { TypeKind: TypeKind.Delegate } directDelegate)
        {
            delegateType = directDelegate;
            return true;
        }

        return TryGetDelegateType(type, out delegateType);
    }

    private static TypeSymbol Unwrap(TypeSymbol typeInput)
    {
        var type = Unalias(typeInput);
        return type is NullableTypeSymbol nullable ? nullable.UnderlyingType : type;
    }

    private static TypeSymbol Unalias(TypeSymbol typeInput)
    {
        var type = typeInput;
        while (type.IsAlias && type.UnderlyingSymbol is TypeSymbol underlying)
            type = underlying;

        return type;
    }

    private static bool IsExpressionNamespace(NamespaceSymbol? ns) => ns is
    {
        Name: "Expressions",
        ContainingNamespace:
        {
            Name: "Linq",
            ContainingNamespace:
            {
                Name: "System",
                ContainingNamespace.IsGlobalNamespace: true
            }
        }
    };
}
