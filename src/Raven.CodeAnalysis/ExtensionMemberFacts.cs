using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class ExtensionMemberFacts
{
    internal static bool HasStaticExtensionMembers(NamedTypeSymbol type)
        => type.GetExtensionReceiverType() is not null ||
            type is IExtensionTypeInfo { HasMemberLevelExtensions: true };
}
