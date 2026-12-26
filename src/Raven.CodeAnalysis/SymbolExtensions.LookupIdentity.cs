using System;
using System.Linq;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public static partial class SymbolExtensions
{
    internal static string GetLookupIdentityKey(this Symbol symbol)
    {
        var underlying = symbol.UnderlyingSymbol;

        return underlying switch
        {
            MethodSymbol method => GetMethodLookupIdentityKey(method),
            PropertySymbol property => GetPropertyLookupIdentityKey(property),
            TypeSymbol type => GetTypeLookupIdentityKey(type),
            _ => $"{underlying.Kind}:{underlying.MetadataName}"
        };
    }

    internal static string GetShallowLookupIdentityKey(this Symbol symbol)
    {
        var underlying = symbol.UnderlyingSymbol;

        return underlying switch
        {
            MethodSymbol method => GetMethodShallowLookupIdentityKey(method),
            PropertySymbol property => GetPropertyShallowLookupIdentityKey(property),
            TypeSymbol type => GetTypeLookupIdentityKey(type),
            _ => $"{underlying.Kind}:{underlying.MetadataName}"
        };
    }

    private static string GetMethodShallowLookupIdentityKey(MethodSymbol method)
    {
        var definition = UnwrapMethodDefinition(method);
        var typeArguments = method.TypeArguments.IsDefaultOrEmpty
            ? string.Empty
            : string.Join(",", method.TypeArguments.Select(static type => GetTypeLookupIdentityKey(type)));

        if (definition is IMethodLookupIdentity identity)
            return $"MP:{identity.ShallowDeclarationLookupKey}|{method.Arity}|{typeArguments}";

        var containingType = GetTypeLookupIdentityKey(definition.ContainingType);
        var parameters = string.Join(",", definition.Parameters.Select(static p => $"{p.RefKind}:{GetTypeLookupIdentityKey(p.Type)}"));
        return $"M:{containingType}|{definition.MetadataName}|{method.Arity}|{typeArguments}|{parameters}";
    }

    private static MethodSymbol UnwrapMethodDefinition(MethodSymbol method)
    {
        if (method is ConstructedMethodSymbol constructedMethod)
            return UnwrapMethodDefinition(constructedMethod.Definition);

        return method.OriginalDefinition ?? method;
    }

    private static string GetPropertyShallowLookupIdentityKey(PropertySymbol property)
    {
        var definition = property.OriginalDefinition ?? property;
        var containingType = GetTypeLookupIdentityKey(definition.ContainingType);
        var parameters = string.Join(",", definition.Parameters.Select(static p => $"{p.RefKind}:{GetTypeLookupIdentityKey(p.Type)}"));
        return $"P:{containingType}|{definition.MetadataName}|{parameters}";
    }

    private static string GetMethodLookupIdentityKey(MethodSymbol method)
    {
        var definition = method.OriginalDefinition ?? method;
        var containingType = GetTypeLookupIdentityKey(definition.ContainingType);
        var parameters = string.Join(",", method.Parameters.Select(static p => $"{p.RefKind}:{GetTypeLookupIdentityKey(p.Type)}"));
        var typeArguments = method.TypeArguments.IsDefaultOrEmpty
            ? string.Empty
            : string.Join(",", method.TypeArguments.Select(static type => GetTypeLookupIdentityKey(type)));
        var returnType = GetTypeLookupIdentityKey(method.ReturnType);
        return $"M:{containingType}|{definition.MetadataName}|{method.Arity}|{typeArguments}|{parameters}|{returnType}";
    }

    private static string GetPropertyLookupIdentityKey(PropertySymbol property)
    {
        var definition = property.OriginalDefinition ?? property;
        var containingType = GetTypeLookupIdentityKey(definition.ContainingType);
        var parameters = string.Join(",", property.Parameters.Select(static p => $"{p.RefKind}:{GetTypeLookupIdentityKey(p.Type)}"));
        var propertyType = GetTypeLookupIdentityKey(property.Type);
        return $"P:{containingType}|{definition.MetadataName}|{parameters}|{propertyType}";
    }

    private static string GetTypeLookupIdentityKey(TypeSymbol? type)
    {
        if (type is null)
            return string.Empty;

        if (type is FunctionReturnTypeSymbol projection)
            return $"FR:{GetTypeLookupIdentityKey(projection.FunctionType)}";

        if (type is StructuralFunctionTypeSymbol function)
            return $"SF:[{string.Join(";", function.ParameterTypes.Select((parameter, index) => $"{function.ParameterRefKinds[index]}:{GetTypeLookupIdentityKey(parameter)}"))}]->{GetTypeLookupIdentityKey(function.ReturnType)}";

        if (type is StructuralUnionTypeSymbol union)
            return $"SU:[{string.Join(";", union.ConstituentTypes.Select(GetTypeLookupIdentityKey).Order(StringComparer.Ordinal))}]";

        if (type is IntersectionTypeSymbol intersection)
            return $"SI:[{string.Join(";", intersection.ConstituentTypes.Select(GetTypeLookupIdentityKey).Order(StringComparer.Ordinal))}]";

        if (type is StructuralTupleTypeSymbol tuple)
            return $"ST:[{string.Join(";", tuple.TupleElements.Select(element => GetTypeLookupIdentityKey(element.Type)))}]";

        if (type is PointerTypeSymbol pointer)
            return $"PTR:{GetTypeLookupIdentityKey(pointer.PointedAtType)}";

        if (type is ArrayTypeSymbol array)
            return $"A:{array.Rank}:{GetTypeLookupIdentityKey(array.ElementType)}";

        if (type is NullableTypeSymbol nullable)
            return $"N:{GetTypeLookupIdentityKey(nullable.UnderlyingType)}";

        if (type is TypeParameterSymbol typeParameter)
            return $"TP:{typeParameter.ContainingSymbol?.MetadataName}:{typeParameter.MetadataName}";

        var definition = type.OriginalDefinition ?? type;
        var container = GetTypeLookupIdentityKey(definition.ContainingType);
        if (string.IsNullOrEmpty(container))
            container = GetNamespaceLookupIdentityKey(definition.ContainingNamespace);

        var typeArguments = type is NamedTypeSymbol namedType && !namedType.TypeArguments.IsDefaultOrEmpty
            ? $"<{string.Join(",", namedType.TypeArguments.Select(static typeArgument => GetTypeLookupIdentityKey(typeArgument)))}>"
            : string.Empty;

        return $"T:{container}|{definition.MetadataName}{typeArguments}";
    }

    private static string GetNamespaceLookupIdentityKey(NamespaceSymbol? namespaceSymbol)
    {
        if (namespaceSymbol is null)
            return string.Empty;

        var containing = GetNamespaceLookupIdentityKey(namespaceSymbol.ContainingNamespace);
        return string.IsNullOrEmpty(containing)
            ? namespaceSymbol.MetadataName
            : $"{containing}.{namespaceSymbol.MetadataName}";
    }

}
