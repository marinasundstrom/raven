using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public static partial class SymbolExtensions
{
    public static TypeSymbol? GetExtensionReceiverType(this PropertySymbol property)
    {
        if (property.GetMethod?.GetExtensionReceiverType() is { } getterReceiver)
            return getterReceiver;

        if (property.SetMethod?.GetExtensionReceiverType() is { } setterReceiver)
            return setterReceiver;

        if (property is SourcePropertySymbol sourceProperty && sourceProperty.IsDeclaredInExtension)
            return sourceProperty.ExtensionReceiverType;

        if (property.ContainingType?.GetExtensionReceiverType() is { } containerReceiver)
            return containerReceiver;

        return property.ContainingType is IExtensionReceiverResolver resolver
            ? resolver.GetExtensionReceiverType(property)
            : null;
    }

    public static TypeSymbol? GetExtensionReceiverType(this MethodSymbol method)
    {
        if (method is ProjectedMethodSymbol)
            return null;

        if (method.MethodKind is MethodKind.Conversion or MethodKind.UserDefinedOperator &&
            !method.Parameters.IsDefaultOrEmpty)
        {
            return method.Parameters[0].Type;
        }

        if (method.IsExtensionMethod && !method.Parameters.IsDefaultOrEmpty)
            return method.Parameters[0].Type;

        var resolver = method.OriginalDefinition?.ContainingType as IExtensionReceiverResolver
            ?? method.ContainingType as IExtensionReceiverResolver;
        if (resolver?.GetExtensionReceiverType(method) is { } providerReceiver)
            return providerReceiver;

        if (method.ContainingType is SourceNamedTypeSymbol sourceType &&
            sourceType.IsExtensionDeclaration &&
            sourceType.ExtensionReceiverType is { } extensionReceiverType)
        {
            var containerParameters = sourceType.TypeParameters;
            var methodParameters = method.TypeParameters;

            if (!containerParameters.IsDefaultOrEmpty &&
                methodParameters.Length >= containerParameters.Length)
            {
                var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
                for (int i = 0; i < containerParameters.Length; i++)
                    map[containerParameters[i]] = methodParameters[i];

                return SubstituteTypeParameters(extensionReceiverType, map);
            }

            return extensionReceiverType;
        }

        return method.ContainingType?.GetExtensionReceiverType();
    }

    public static TypeSymbol? GetExtensionReceiverType(this NamedTypeSymbol type)
    {
        return type switch
        {
            IExtensionTypeInfo info => info.ExtensionReceiverType,
            SourceNamedTypeSymbol sourceType when sourceType.IsExtensionDeclaration => sourceType.ExtensionReceiverType,
            _ => null
        };
    }

    public static TypeSymbol? GetExtensionReceiverType(this Symbol symbol)
    {
        return symbol switch
        {
            MethodSymbol method => method.GetExtensionReceiverType(),
            PropertySymbol property => property.GetExtensionReceiverType(),
            NamedTypeSymbol type => type.GetExtensionReceiverType(),
            _ => null
        };
    }

    private static bool IsInstanceExtensionMemberCore(MethodSymbol method)
    {
        if (method.IsExtensionMethod)
            return true;

        var receiverType = method.GetExtensionReceiverType();
        if (receiverType is null)
            return false;

        if (method.Parameters.IsDefaultOrEmpty || method.Parameters.Length == 0)
            return false;

        return SymbolEqualityComparer.Default.Equals(receiverType, method.Parameters[0].Type);
    }

    internal static ExtensionMemberKind GetExtensionMemberKind(MethodSymbol method)
        => IsInstanceExtensionMemberCore(method) ? ExtensionMemberKind.Instance
            : method.GetExtensionReceiverType() is not null ? ExtensionMemberKind.Static
            : ExtensionMemberKind.None;
}
