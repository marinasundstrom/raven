namespace Raven.CodeAnalysis;

internal interface ExtensionScopeLookupServices : ExtensionScopeServices, ExtensionConstraintServices
{
    bool IsSymbolAccessible(Symbol symbol);
}

internal static class ExtensionScopeLookup
{
    internal static IEnumerable<MethodSymbol> MethodsByName(ExtensionScopeLookupServices services,
        NamespaceOrTypeSymbol scope, string? name)
    {
        if (string.IsNullOrEmpty(name))
            yield break;

        foreach (MethodSymbol method in ExtensionScopeDiscovery.Enumerate(services, scope, name, false, ExtensionMemberKinds.InstanceMethods))
        {
            if (services.IsSymbolAccessible(method))
                yield return method;
        }
    }

    internal static IEnumerable<MethodSymbol> Methods(ExtensionScopeLookupServices services,
        NamespaceOrTypeSymbol scope, string? name, TypeSymbol? receiver, bool partialMatch, bool isStatic)
    {
        if (receiver is null || receiver.TypeKind == TypeKind.Error)
            yield break;

        var kind = isStatic ? ExtensionMemberKinds.StaticMethods : ExtensionMemberKinds.InstanceMethods;
        var applicability = new ExtensionReceiverApplicability(services);
        foreach (MethodSymbol method in ExtensionScopeDiscovery.Enumerate(services, scope, name, partialMatch, kind))
        {
            if (isStatic && FrameworkProjectionCatalog.IsProjectionAdapter(method))
                continue;

            var match = isStatic
                ? applicability.MatchStatic(method, receiver, partialMatch)
                : applicability.MatchMethod(method, receiver, partialMatch);
            if (match is { } construction && services.IsSymbolAccessible(method))
                yield return construction.ConstructMethod(method);
        }
    }

    internal static IEnumerable<PropertySymbol> Properties(ExtensionScopeLookupServices services,
        NamespaceOrTypeSymbol scope, string? name, TypeSymbol? receiver, bool partialMatch, bool isStatic)
    {
        if (receiver is null || receiver.TypeKind == TypeKind.Error)
            yield break;

        var kind = isStatic ? ExtensionMemberKinds.StaticProperties : ExtensionMemberKinds.InstanceProperties;
        var applicability = new ExtensionReceiverApplicability(services);
        foreach (PropertySymbol property in ExtensionScopeDiscovery.Enumerate(services, scope, name, partialMatch, kind))
        {
            var match = isStatic
                ? applicability.MatchStatic(property, receiver, partialMatch)
                : applicability.MatchProperty(property, receiver, partialMatch);
            if (match is { } construction && services.IsSymbolAccessible(property))
                yield return construction.ConstructProperty(property);
        }
    }
}
