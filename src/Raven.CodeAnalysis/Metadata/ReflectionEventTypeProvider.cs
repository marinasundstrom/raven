using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionEventTypeProvider
{
    TypeSymbol ErrorTypeSymbol { get; }

    TypeSymbol? ResolveType(EventInfo eventInfo);

    EventSymbol? ResolveEventSymbol(EventInfo eventInfo);
}
