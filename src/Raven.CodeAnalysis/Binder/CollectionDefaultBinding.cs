using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface CollectionDefaultServices
{
    (string Exposed, string Implementation) ItemDefaults { get; }
    (string Exposed, string Implementation) KeyedDefaults { get; }
    NamedTypeSymbol? LookupProvider(string metadataName);
    bool CanAccessProviderMember(MethodSymbol member);
    bool UsesDictionaryFactory(NamedTypeSymbol target);

    IEnumerable<Symbol> LookupAddMembers(NamedTypeSymbol target);
    void ReportInvalidProvider(SyntaxNode syntax, string destination);
}

internal readonly record struct CollectionProvider(NamedTypeSymbol Implementation, NamedTypeSymbol Exposed, MethodSymbol Add);

internal static class CollectionDefaultBinding
{
    internal static CollectionProvider? Resolve(CollectionDefaultServices services, SyntaxNode syntax,
        (string Exposed, string Implementation) names, TypeSymbol[] arguments)
        => ResolveProvider(services, syntax, names, arguments, services.LookupProvider(names.Exposed), null);

    internal static CollectionProvider? ResolveProvider(CollectionDefaultServices services, SyntaxNode syntax,
        (string Exposed, string Implementation) names, TypeSymbol[] arguments, NamedTypeSymbol? contract, NamedTypeSymbol? exposed)
    {
        if (contract is null)
        {
            services.ReportInvalidProvider(syntax, names.Exposed);
            return null;
        }

        var definition = names.Implementation == names.Exposed ? contract : services.LookupProvider(names.Implementation);
        if (definition is null)
        {
            services.ReportInvalidProvider(syntax, names.Implementation);
            return null;
        }

        var provider = (NamedTypeSymbol)definition.Construct(arguments);
        if (FindInsertion(services, provider, arguments.Length) is not { } add)
        {
            services.ReportInvalidProvider(syntax, names.Implementation);
            return null;
        }

        exposed ??= ReferenceEquals(contract, definition) ? provider : (NamedTypeSymbol)contract.Construct(arguments);
        return new CollectionProvider(provider, exposed, add);
    }

    internal static MethodSymbol? FindInsertion(CollectionDefaultServices services, NamedTypeSymbol target, int parameterCount)
    {
        if (target.IsAbstract || (!CanConstruct(services, target) &&
            (parameterCount != 2 || !services.UsesDictionaryFactory(target))))
            return null;

        foreach (var member in services.LookupAddMembers(target))
        {
            if (member is MethodSymbol { IsStatic: false } method && method.Parameters.Length == parameterCount &&
                services.CanAccessProviderMember(method))
                return method;
        }
        return null;
    }

    private static bool CanConstruct(CollectionDefaultServices services, NamedTypeSymbol provider)
    {
        foreach (var constructor in provider.Constructors)
        {
            if (!constructor.IsStatic && constructor.Parameters.IsEmpty && services.CanAccessProviderMember(constructor))
                return true;
        }
        return false;
    }
}
