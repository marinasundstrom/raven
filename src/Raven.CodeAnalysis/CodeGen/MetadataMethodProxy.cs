using System.Collections.Immutable;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed record MetadataMethodProxy(MethodSymbol Method, ImmutableDictionary<RuntimeTypeParameterKey, GenericSlot> Aliases);
