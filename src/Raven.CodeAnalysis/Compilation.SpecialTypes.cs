using System.Collections.Concurrent;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

internal interface SpecialTypeLookupServices : SourceTypeLookupServices
{
    NamedTypeSymbol UnitTypeSymbol { get; }
    NamedTypeSymbol MissingSpecialType { get; }
    bool EnsureObjectRootDeclared();
}

public partial class Compilation : SpecialTypeLookupServices
{
    private readonly ConcurrentDictionary<SpecialType, NamedTypeSymbol> _specialTypeCache = new();

    NamedTypeSymbol SpecialTypeLookupServices.MissingSpecialType => (NamedTypeSymbol)ErrorTypeSymbol;

    bool SpecialTypeLookupServices.EnsureObjectRootDeclared()
    {
        if (IsSetupComplete)
            EnsureSourceTypeDeclarationsDeclared();
        return _sourceTypeDeclarationsDeclared;
    }

    public NamedTypeSymbol GetSpecialType(SpecialType specialType)
    {
        EnsureSetup();
        return LookupSpecialType(this, specialType);
    }

    internal NamedTypeSymbol GetPrimitiveMemberProvider(SpecialType specialType)
    {
        EnsureSetup();
        return LookupPrimitiveMemberProvider(this, specialType);
    }

    internal NamedTypeSymbol LookupSpecialType(SpecialTypeLookupServices services, SpecialType specialType)
    {
        if (specialType == SpecialType.Never)
            return NeverType;
        if (specialType == SpecialType.System_Unit)
            return services.UnitTypeSymbol;

        if (MetadataTypePolicy.UsesSourceCore(Options))
            return LookupSpecialTypeDeclaration(services, services.Runtime.GetSpecialTypeMetadataName(specialType))
                ?? MissingSpecialType(services);

        if (specialType == SpecialType.System_Object && services.Runtime.UsesSourceObjectRoot && services.EnsureObjectRootDeclared())
            return _sourceObjectRoot ?? MissingSpecialType(services);

        if (_specialTypeCache.TryGetValue(specialType, out var cached))
            return cached;

        // A provider can query a special type before its preferred owner has loaded.
        var resolved = ResolveSpecialType(services, specialType) ?? MissingSpecialType(services);
        return IsSetupComplete ? _specialTypeCache.GetOrAdd(specialType, resolved) : resolved;
    }

    private NamedTypeSymbol MissingSpecialType(SpecialTypeLookupServices services) =>
        IsSetupComplete ? services.MissingSpecialType : new ErrorTypeSymbolImplementation("Error", null, [], []);

    private NamedTypeSymbol? LookupSpecialTypeDeclaration(SpecialTypeLookupServices services, string name)
    {
        if (IsSetupComplete)
            return services.LookupSourceType(name, typesOnly: true);
        return _sourceModule?.ContainingAssembly.GetTypeByMetadataName(name);
    }

    internal NamedTypeSymbol LookupPrimitiveMemberProvider(SpecialTypeLookupServices services, SpecialType specialType)
    {
        var storage = LookupSpecialType(services, specialType);
        if (!MetadataTypePolicy.UsesSourcePrimitive(Options, specialType))
            return storage;

        return LookupSpecialTypeDeclaration(services, storage.ToFullyQualifiedMetadataName()) ?? MissingSpecialType(services);
    }

    private NamedTypeSymbol? ResolveSpecialType(SpecialTypeLookupServices services, SpecialType specialType)
    {
        var name = services.Runtime.GetSpecialTypeMetadataName(specialType);
        var imports = Options.MetadataImportOptions;
        if (specialType == SpecialType.System_Object && imports?.ObjectAssemblyName is { } objectProvider)
        {
            var selected = LookupReferenceType(name, objectProvider);
            return MetadataTypePolicy.IsImportedObjectRoot(Options, selected) ? selected : null;
        }

        if (imports is not null && imports.PrimitiveAssemblies.TryGetValue(specialType, out var provider))
        {
            var selected = LookupReferenceType(name, provider);
            return selected?.SpecialType == specialType ? selected : null;
        }

        if (imports?.AsyncAssemblyName is { } asyncProvider && MetadataTypePolicy.IsAsyncContractType(specialType))
        {
            var selected = MetadataTypePolicy.UsesSourceAsyncProvider(Options, AssemblyName)
                ? LookupSpecialTypeDeclaration(services, name)
                : LookupReferenceType(name, asyncProvider);
            return selected?.SpecialType == specialType ? selected : null;
        }

        var type = LookupReferenceType(name);
        var preferred = services.Runtime.PreferredSpecialTypeAssemblyName;
        if (type?.ContainingAssembly is { } assembly && !string.Equals(assembly.Name, preferred, StringComparison.OrdinalIgnoreCase))
            return LookupReferenceType(name, preferred) ?? type;

        return type;
    }
}
