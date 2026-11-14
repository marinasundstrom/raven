using System.Collections.Immutable;
using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionParameterTypeProvider : ReflectionAttributeTypeProvider
{
    bool UsesStructuralFunctions { get; }

    TypeSymbol ErrorTypeSymbol { get; }

    TypeSymbol? ResolveType(ParameterInfo parameterInfo);

    TypeSymbol GetSpecialType(SpecialType specialType);

    TypeSymbol CreateStructuralFunctionType(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result);
}
