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

        return ResolvePropertyReceiver(property);
    }

    private static TypeSymbol? ResolvePropertyReceiver(PropertySymbol property)
    {
        if (property is SourcePropertySymbol sourceProperty && sourceProperty.IsDeclaredInExtension)
            return sourceProperty.ExtensionReceiverType;

        var owner = property.ContainingType;
        if (owner?.GetExtensionReceiverType() is { } containerReceiver)
            return containerReceiver;

        return owner is IExtensionReceiverResolver resolver
            ? resolver.GetExtensionReceiverType(property)
            : null;
    }

    public static TypeSymbol? GetExtensionReceiverType(this MethodSymbol method)
    {
        if (method is ProjectedMethodSymbol)
            return null;

        // An extension operator's parameters are operands, including the first one.
        if (method.MethodKind == MethodKind.UserDefinedOperator && method.ContainingType is not null &&
            method.IsStatic && ResolveDeclaredReceiver(method) is { } declared)
            return declared;

        if (method.MethodKind is MethodKind.Conversion or MethodKind.UserDefinedOperator || method.IsExtensionMethod)
        {
            if (!MethodParameterQueries.TryGetFirstType(method, out var parameter))
                return null;
            if (parameter is not null)
                return parameter;
        }

        return ResolveDeclaredReceiver(method);
    }

    private static TypeSymbol? ResolveDeclaredReceiver(MethodSymbol method)
    {
        var owner = method.ContainingType;
        var definition = method.OriginalDefinition;
        var resolver = definition is not null && !ReferenceEquals(definition, method)
            ? definition.ContainingType as IExtensionReceiverResolver
            : null;
        resolver ??= owner as IExtensionReceiverResolver;
        if (resolver?.GetExtensionReceiverType(method) is { } providerReceiver)
            return providerReceiver;

        if (owner is SourceNamedTypeSymbol sourceType &&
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

        return owner?.GetExtensionReceiverType();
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

    internal static ExtensionMemberKind GetExtensionMemberKind(MethodSymbol method)
        => ClassifyMethod(method) ?? ExtensionMemberKind.None;

    // An unavailable signature cannot establish either instance or static membership.
    private static ExtensionMemberKind? ClassifyMethod(MethodSymbol method)
    {
        if (method is ProjectedMethodSymbol)
            return ExtensionMemberKind.None;
        if (method.IsExtensionMethod)
            return ExtensionMemberKind.Instance;
        if (method.MethodKind == MethodKind.UserDefinedOperator && method.ContainingType is not null &&
            method.IsStatic && ResolveDeclaredReceiver(method) is not null)
            return ExtensionMemberKind.Static;

        if (method.MethodKind is MethodKind.Conversion or MethodKind.UserDefinedOperator)
        {
            if (!MethodParameterQueries.TryGetFirstType(method, out var operand))
                return null;
            if (operand is not null)
                return ExtensionMemberKind.Instance;

            return ResolveDeclaredReceiver(method) is null ? ExtensionMemberKind.None : ExtensionMemberKind.Static;
        }

        var receiver = ResolveDeclaredReceiver(method);
        if (receiver is null)
            return ExtensionMemberKind.None;
        if (!MethodParameterQueries.TryGetFirstType(method, out var parameter))
            return null;

        return parameter is not null && SymbolEqualityComparer.Default.Equals(receiver, parameter)
            ? ExtensionMemberKind.Instance
            : ExtensionMemberKind.Static;
    }

    internal static ExtensionMemberKind GetExtensionMemberKind(PropertySymbol property)
    {
        if (property is SourcePropertySymbol { IsDeclaredInExtension: true })
            return ExtensionMemberKind.Instance;

        var getter = property.GetMethod;
        var accessor = getter ?? property.SetMethod;
        if (accessor is not null)
        {
            var kind = ClassifyMethod(accessor);
            if (kind != ExtensionMemberKind.None)
                return kind ?? ExtensionMemberKind.None;

            if (getter is not null && property.SetMethod?.GetExtensionReceiverType() is not null)
                return ExtensionMemberKind.Static;
        }

        return ResolvePropertyReceiver(property) is null ? ExtensionMemberKind.None : ExtensionMemberKind.Static;
    }
}
