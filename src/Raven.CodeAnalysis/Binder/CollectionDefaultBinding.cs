using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface CollectionDefaultServices
{
    (string Exposed, string Implementation) ItemDefaults { get; }
    (string Exposed, string Implementation) KeyedDefaults { get; }
    NamedTypeSymbol? LookupProvider(string metadataName);
    bool CanAccessProviderMember(MethodSymbol member);
    MethodSymbol? LookupAdd(NamedTypeSymbol target, int parameterCount);
    void ReportInvalidProvider(SyntaxNode syntax, string destination);
}

internal readonly record struct CollectionProvider(NamedTypeSymbol Implementation, NamedTypeSymbol Exposed, MethodSymbol Add);

internal static class CollectionDefaultBinding
{
    internal static CollectionProvider? Resolve(CollectionDefaultServices services, SyntaxNode syntax,
        (string Exposed, string Implementation) names, TypeSymbol[] arguments)
    {
        if (services.LookupProvider(names.Exposed) is not { } contract)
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
        if (provider.IsAbstract || !CanConstruct(services, provider) ||
            services.LookupAdd(provider, arguments.Length) is not { } add)
        {
            services.ReportInvalidProvider(syntax, names.Implementation);
            return null;
        }

        var exposed = ReferenceEquals(contract, definition) ? provider : (NamedTypeSymbol)contract.Construct(arguments);
        return new CollectionProvider(provider, exposed, add);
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
