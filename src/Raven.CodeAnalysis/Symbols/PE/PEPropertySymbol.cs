using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEPropertySymbol : PESymbol, PropertySymbol
{
    internal override string DocumentationMemberId => DocumentationCommentIdBuilder.GetPropertyMemberId(GetPropertyInfo());

    private readonly ReflectionPropertyTypeProvider _reflectionTypeLoader;
    private readonly PropertyInfo _propertyInfo;
    private TypeSymbol? _type;
    private Accessibility? _accessibility;
    private ImmutableArray<PropertySymbol>? _explicitInterfaceImplementations;
    private ImmutableArray<AttributeData>? _attributes;
    private string? _name;
    private string? _extensionMarkerName;

    public PEPropertySymbol(ReflectionPropertyTypeProvider reflectionTypeLoader, PropertyInfo propertyInfo, NamedTypeSymbol containingType, Location[] locations)
        : base(containingType, containingType, containingType.ContainingNamespace, locations)
    {
        _reflectionTypeLoader = reflectionTypeLoader;
        _propertyInfo = propertyInfo;
    }

    public override SymbolKind Kind => SymbolKind.Property;

    public override string Name
    {
        get
        {
            if (_name is not null)
            {
                return _name;
            }
            if (_propertyInfo.Name.Contains('.'))
            {
                _name = _propertyInfo.Name.Split('.').Last();
            }
            else
            {
                _name = _propertyInfo.Name;
            }
            return _name;
        }
    }

    public TypeSymbol Type
    {
        get
        {
            _type ??= _reflectionTypeLoader.ResolveType(_propertyInfo)
                ?? _reflectionTypeLoader.ErrorTypeSymbol;
            return _type;
        }
    }

    public MethodSymbol? GetMethod { get; set; }
    public MethodSymbol? SetMethod { get; set; }

    public PropertySymbol OriginalDefinition => this;

    private bool? _isRequired;

    public bool IsRequired
    {
        get
        {
            _isRequired ??= _propertyInfo.GetCustomAttributesData().Any(attribute =>
                attribute.AttributeType.FullName == "System.Runtime.CompilerServices.RequiredMemberAttribute");
            return _isRequired.Value;
        }
    }

    public override Accessibility DeclaredAccessibility
    {
        get
        {
            _accessibility ??= MapAccessibility(_propertyInfo);
            return _accessibility.Value;
        }
    }

    public override bool IsStatic => (_propertyInfo.GetMethod?.IsStatic ?? false) || (_propertyInfo.SetMethod?.IsStatic ?? false);

    public bool IsIndexer => _propertyInfo.GetIndexParameters().Length > 0;

    private ImmutableArray<ParameterSymbol>? _parameters;
    public ImmutableArray<ParameterSymbol> Parameters
    {
        get
        {
            _parameters ??= !IsIndexer ? [] : GetMethod?.Parameters ??
                (SetMethod is { Parameters: var parameters } && !parameters.IsEmpty ? parameters.RemoveAt(parameters.Length - 1) : []);
            return _parameters.Value;
        }
    }

    public ImmutableArray<PropertySymbol> ExplicitInterfaceImplementations
    {
        get
        {
            if (_explicitInterfaceImplementations.HasValue)
                return _explicitInterfaceImplementations.Value;

            var declaringType = _propertyInfo.DeclaringType;
            if (declaringType is null)
            {
                _explicitInterfaceImplementations = ImmutableArray<PropertySymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            // Use one of the accessors to detect explicitness and parse the interface name
            var accessor = _propertyInfo.GetMethod ?? _propertyInfo.SetMethod;
            if (accessor is null)
            {
                _explicitInterfaceImplementations = ImmutableArray<PropertySymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            // Metadata accessor name is something like "Namespace.IFoo`1.get_Value"
            var metadataName = accessor.Name;

            // Fast-path: non-explicit properties have accessor name without a dot
            if (!metadataName.Contains('.'))
            {
                _explicitInterfaceImplementations = ImmutableArray<PropertySymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            var lastDot = metadataName.LastIndexOf('.');
            if (lastDot <= 0)
            {
                _explicitInterfaceImplementations = ImmutableArray<PropertySymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            var ifaceMetadataName = PEExplicitInterfaceNames.Normalize(metadataName.Substring(0, lastDot));   // "Namespace.IFoo`1"
            var ifaceAccessorName = metadataName.Substring(lastDot + 1);  // "get_Value" / "set_Value"

            var builder = ImmutableArray.CreateBuilder<PropertySymbol>();

            foreach (var iface in declaringType.GetInterfaces())
            {
                // Match the constructed interface encoded in the explicit member name.
                var candidateName = PEExplicitInterfaceNames.Format(iface);
                if (!string.Equals(candidateName, ifaceMetadataName, StringComparison.Ordinal))
                    continue;

                // We have the right interface. Now find the matching property on that interface.
                foreach (var ifaceProp in iface.GetProperties(
                             BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static))
                {
                    var ifaceGet = ifaceProp.GetMethod;
                    var ifaceSet = ifaceProp.SetMethod;

                    if (ifaceGet is null && ifaceSet is null)
                        continue;

                    bool accessorNameMatches =
                        (ifaceGet != null && string.Equals(ifaceGet.Name, ifaceAccessorName, StringComparison.Ordinal)) ||
                        (ifaceSet != null && string.Equals(ifaceSet.Name, ifaceAccessorName, StringComparison.Ordinal));

                    if (!accessorNameMatches)
                        continue;

                    if (!PropertySignaturesMatch(_propertyInfo, ifaceProp))
                        continue;

                    var ifacePropSymbol = _reflectionTypeLoader.ResolvePropertySymbol(ifaceProp);
                    if (ifacePropSymbol is not null)
                        builder.Add(ifacePropSymbol);
                }
            }

            _explicitInterfaceImplementations = builder.ToImmutable();
            return _explicitInterfaceImplementations.Value;
        }
    }


    private static bool PropertySignaturesMatch(PropertyInfo impl, PropertyInfo iface)
    {
        // Property type
        if (!TypesEqual(impl.PropertyType, iface.PropertyType))
            return false;

        // Indexer parameters
        var implIdx = impl.GetIndexParameters();
        var ifaceIdx = iface.GetIndexParameters();

        if (implIdx.Length != ifaceIdx.Length)
            return false;

        for (int i = 0; i < implIdx.Length; i++)
        {
            if (!TypesEqual(implIdx[i].ParameterType, ifaceIdx[i].ParameterType))
                return false;
        }

        return true;
    }

    private static bool TypesEqual(Type a, Type b)
    {
        return PEReflectionTypeIdentity.AreEquivalent(a, b);
    }

    public PropertyInfo GetPropertyInfo()
    {
        return _propertyInfo;
    }

    public override ImmutableArray<AttributeData> GetAttributes()
    {
        if (_attributes.HasValue)
            return _attributes.Value;

        try
        {
            _attributes = ImmutableArray.CreateRange(
                _propertyInfo.GetCustomAttributesData()
                    .Select(attribute => PEAttributeDataFactory.Create(_reflectionTypeLoader, attribute))
                    .OfType<AttributeData>());
        }
        catch
        {
            _attributes = ImmutableArray<AttributeData>.Empty;
        }

        return _attributes.Value;
    }

    internal bool TryGetExtensionMarkerName(out string markerName)
    {
        markerName = _extensionMarkerName ?? string.Empty;

        if (_extensionMarkerName is not null)
            return markerName.Length > 0;

        try
        {
            foreach (var attribute in _propertyInfo.GetCustomAttributesData())
            {
                if (attribute.AttributeType.FullName is not ("System.Runtime.CompilerServices.ExtensionMarkerAttribute" or "System.Runtime.CompilerServices.ExtensionMarkerNameAttribute"))
                    continue;

                if (attribute.ConstructorArguments is [{ Value: string name }])
                {
                    _extensionMarkerName = name;
                    markerName = name;
                    return true;
                }
            }
        }
        catch (Exception)
        {
            _extensionMarkerName = string.Empty;
            return false;
        }

        _extensionMarkerName = string.Empty;
        return false;
    }
}
