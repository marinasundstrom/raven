using System.Collections.Immutable;
using System.Linq;

namespace Raven.CodeAnalysis;

internal interface GenericTypeConstructionServices
{
    TypeSymbol ErrorTypeSymbol { get; }

    bool IsRuntimeArrayShape(NamedTypeSymbol definition);

    TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank = 1, int? fixedLength = null);
}

internal abstract partial class Binder
{
    internal static ResolveTypeResult ConstructGeneric(GenericTypeConstructionServices services,
        NamedTypeSymbol type, ImmutableArray<TypeSymbol> arguments)
    {
        var definition = GetConstructionDefinition(type);
        if (definition.Arity != arguments.Length)
        {
            return new ResolveTypeResult
            {
                ResolvedType = services.ErrorTypeSymbol,
                ResolvedNamedDefinition = definition,
                ResolvedTypeArguments = arguments,
                Failed = true,
                FailureKinds = [TypeResolutionFailureKind.ArityMismatch]
            };
        }

        return new ResolveTypeResult
        {
            ResolvedType = arguments.Length == 1 && services.IsRuntimeArrayShape(definition)
                ? services.CreateArrayTypeSymbol(arguments[0])
                : definition.Construct(arguments.ToArray()),
            ResolvedNamedDefinition = definition,
            ResolvedTypeArguments = arguments
        };
    }

    private static NamedTypeSymbol GetConstructionDefinition(NamedTypeSymbol type)
    {
        // Outer<int>.Middle.Inner<U> carries substitutions through Middle even though its arity is zero.
        if (type.ContainingType is { } owner && owner.OriginalDefinition is NamedTypeSymbol original &&
            !ReferenceEquals(owner, original))
            return type;

        return type.ConstructedFrom as NamedTypeSymbol ?? type.OriginalDefinition as NamedTypeSymbol ?? type;
    }
}
