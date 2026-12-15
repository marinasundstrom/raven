using System.Collections.Immutable;
using System.Linq;
using System.Reflection;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal sealed partial class PEEventSymbol : PESymbol, EventSymbol
{
    internal override string DocumentationMemberId => DocumentationCommentIdBuilder.GetEventMemberId(GetEventInfo());

    private readonly ReflectionEventTypeProvider _reflectionTypeLoader;
    private readonly EventInfo _eventInfo;
    private TypeSymbol? _type;
    private Accessibility? _accessibility;
    private ImmutableArray<EventSymbol>? _explicitInterfaceImplementations;
    private string? _name;

    public PEEventSymbol(ReflectionEventTypeProvider reflectionTypeLoader, EventInfo eventInfo, NamedTypeSymbol containingType, Location[] locations)
        : base(containingType, containingType, containingType.ContainingNamespace, locations)
    {
        _reflectionTypeLoader = reflectionTypeLoader;
        _eventInfo = eventInfo;
    }

    public override SymbolKind Kind => SymbolKind.Event;

    public override string Name
    {
        get
        {
            if (_name is not null)
            {
                return _name;
            }

            if (_eventInfo.Name.Contains('.'))
            {
                _name = _eventInfo.Name.Split('.').Last();
            }
            else
            {
                _name = _eventInfo.Name;
            }

            return _name;
        }
    }

    public TypeSymbol Type
    {
        get
        {
            _type ??= _reflectionTypeLoader.ResolveType(_eventInfo)
                ?? _reflectionTypeLoader.ErrorTypeSymbol;
            return _type;
        }
    }

    public MethodSymbol? AddMethod { get; set; }

    public MethodSymbol? RemoveMethod { get; set; }

    public override Accessibility DeclaredAccessibility
    {
        get
        {
            _accessibility ??= MapAccessibility(_eventInfo);
            return _accessibility.Value;
        }
    }

    public override bool IsStatic => (_eventInfo.AddMethod?.IsStatic ?? false) || (_eventInfo.RemoveMethod?.IsStatic ?? false);

    public ImmutableArray<EventSymbol> ExplicitInterfaceImplementations
    {
        get
        {
            if (_explicitInterfaceImplementations.HasValue)
                return _explicitInterfaceImplementations.Value;

            var declaringType = _eventInfo.DeclaringType;
            if (declaringType is null)
            {
                _explicitInterfaceImplementations = ImmutableArray<EventSymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            var accessor = _eventInfo.AddMethod ?? _eventInfo.RemoveMethod;
            if (accessor is null)
            {
                _explicitInterfaceImplementations = ImmutableArray<EventSymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            var metadataName = accessor.Name;

            if (!metadataName.Contains('.'))
            {
                _explicitInterfaceImplementations = ImmutableArray<EventSymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            var lastDot = metadataName.LastIndexOf('.');
            if (lastDot <= 0)
            {
                _explicitInterfaceImplementations = ImmutableArray<EventSymbol>.Empty;
                return _explicitInterfaceImplementations.Value;
            }

            var ifaceMetadataName = PEExplicitInterfaceNames.Normalize(metadataName.Substring(0, lastDot));
            var ifaceAccessorName = metadataName.Substring(lastDot + 1);

            var builder = ImmutableArray.CreateBuilder<EventSymbol>();

            foreach (var iface in declaringType.GetInterfaces())
            {
                var candidateName = PEExplicitInterfaceNames.Format(iface);
                if (!string.Equals(candidateName, ifaceMetadataName, StringComparison.Ordinal))
                    continue;

                foreach (var ifaceEvent in iface.GetEvents(
                             BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Instance | BindingFlags.Static))
                {
                    var ifaceAdd = ifaceEvent.AddMethod;
                    var ifaceRemove = ifaceEvent.RemoveMethod;

                    if (ifaceAdd is null && ifaceRemove is null)
                        continue;

                    bool accessorNameMatches =
                        (ifaceAdd != null && string.Equals(ifaceAdd.Name, ifaceAccessorName, StringComparison.Ordinal)) ||
                        (ifaceRemove != null && string.Equals(ifaceRemove.Name, ifaceAccessorName, StringComparison.Ordinal));

                    if (!accessorNameMatches)
                        continue;

                    if (!EventSignaturesMatch(_eventInfo, ifaceEvent))
                        continue;

                    var ifaceEventSymbol = _reflectionTypeLoader.ResolveEventSymbol(ifaceEvent);
                    if (ifaceEventSymbol is not null)
                        builder.Add(ifaceEventSymbol);
                }
            }

            _explicitInterfaceImplementations = builder.ToImmutable();
            return _explicitInterfaceImplementations.Value;
        }
    }


    private static bool EventSignaturesMatch(EventInfo impl, EventInfo iface)
    {
        return TypesEqual(impl.EventHandlerType, iface.EventHandlerType);
    }

    private static bool TypesEqual(Type? a, Type? b)
    {
        return PEReflectionTypeIdentity.AreEquivalent(a, b);
    }

    public EventInfo GetEventInfo()
    {
        return _eventInfo;
    }

}
