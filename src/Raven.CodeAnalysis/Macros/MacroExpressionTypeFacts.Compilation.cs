using System;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroExpressionTypeFacts
{
    public static TypeSymbol? ResolveConstraint(Compilation compilation, Type runtimeType)
        => runtimeType.ContainsGenericParameters ? null : ResolveClosedConstraint(compilation, runtimeType);

    private static TypeSymbol? ResolveClosedConstraint(Compilation compilation, Type runtimeType)
    {
        if (runtimeType.IsArray)
        {
            if (runtimeType.GetElementType() is not { } elementType ||
                ResolveClosedConstraint(compilation, elementType) is not { } element)
                return null;

            return compilation.CreateArrayTypeSymbol(element, runtimeType.GetArrayRank());
        }

        if (runtimeType.IsGenericType)
        {
            var definition = runtimeType.GetGenericTypeDefinition();
            if (compilation.GetTypeByMetadataName(GetMetadataName(definition)) is not NamedTypeSymbol namedDefinition)
                return null;

            var arguments = runtimeType.GetGenericArguments();
            var resolved = new TypeSymbol[arguments.Length];
            for (var index = 0; index < arguments.Length; index++)
            {
                if (ResolveClosedConstraint(compilation, arguments[index]) is not { } argument)
                    return null;
                resolved[index] = argument;
            }

            return namedDefinition.Construct(resolved);
        }

        return compilation.GetTypeByMetadataName(GetMetadataName(runtimeType));
    }

    private static string GetMetadataName(Type type)
    {
        if (type.DeclaringType is not { } declaringType)
            return type.FullName ?? type.Name;

        return $"{GetMetadataName(declaringType)}+{type.Name}";
    }
}
