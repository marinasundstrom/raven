using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class DiscriminatedUnionConversion
{
    // An out slot must match the requested storage, including closed generic arguments.
    internal static MethodSymbol? FindExtractor(NamedTypeSymbol owner, TypeSymbol member)
    {
        foreach (var symbol in owner.GetMembers("TryGetValue"))
        {
            if (symbol is not MethodSymbol method || method.IsStatic ||
                method.DeclaredAccessibility != Accessibility.Public ||
                method.ReturnType.SpecialType != SpecialType.System_Boolean)
                continue;

            if (method.Parameters is [{ RefKind: RefKind.Out } output] &&
                SymbolEqualityComparer.Default.Equals(output.GetByRefElementType(), member))
                return method;
        }

        return null;
    }

    // Null leaves other conversion rules available. None rejects a conflicting case.
    internal static Conversion? Classify(StandardConversionServices host, TypeSymbol source, TypeSymbol destination)
    {
        if (UnionFacts.IsStandardCarrierWidening(source, destination))
            return new Conversion(isImplicit: true, isDiscriminatedUnion: true);

        if (destination.TryGetUnion() is { } target)
        {
            var variant = source.TryGetUnionCase();
            var carrier = Project(source, variant);
            var sameFamily = carrier is not null && SameFamily(carrier, target);
            if (sameFamily && !TypeArgumentsAreCompatible(carrier!, target))
                return Conversion.None;

            if (UnionFacts.GetMemberProvider(target) is not null)
            {
                if ((source.TypeKind != TypeKind.Null || target.IsValueType) &&
                    FindFactory(host, source, UnionFacts.GetProviderFactories(target)) is { } factory)
                    return new Conversion(isImplicit: true, isDiscriminatedUnion: true, methodSymbol: factory);
            }
            else if ((sameFamily || (carrier is null && source.TypeKind != TypeKind.Null)) &&
                destination is NamedTypeSymbol named && FindConstructor(host, source, variant, named) is { } constructor)
            {
                return new Conversion(isImplicit: true, isDiscriminatedUnion: true, constructorSymbol: constructor);
            }
        }

        if (source is NamedTypeSymbol owner && owner.TryGetUnion() is not null &&
            FindExtractor(UnionFacts.GetMemberProvider(owner) ?? owner, destination) is not null)
            return new Conversion(isDiscriminatedUnion: true);

        return null;
    }

    internal static bool MatchesCase(TypeSymbol source, TypeSymbol parameter) =>
        parameter.TryGetUnion() is { } target &&
        Project(source, source.TryGetUnionCase()) is { } carrier &&
        SameFamily(carrier, target) && TypeArgumentsAreCompatible(carrier, target);

    private static NamedTypeSymbol? Project(TypeSymbol source, UnionCaseTypeSymbol? variant)
    {
        if (variant is null)
            return null;

        return source is NamedTypeSymbol named
            ? UnionCarrierInference.Project(named, variant) ?? variant.Union
            : variant.Union;
    }

    private static bool SameFamily(NamedTypeSymbol left, NamedTypeSymbol right) =>
        SymbolEqualityComparer.Default.Equals(left.OriginalDefinition ?? left, right.OriginalDefinition ?? right);

    internal static MethodSymbol? FindFactory(StandardConversionServices host, TypeSymbol source, ImmutableArray<MethodSymbol> factories)
    {
        MethodSymbol? selected = null;
        foreach (var factory in factories)
        {
            if (!SymbolEqualityComparer.Default.Equals(factory.Parameters[0].GetByRefElementType(), source))
                continue;
            if (selected is not null)
                return null;

            selected = factory;
        }

        if (selected is not null)
            return selected;

        foreach (var factory in factories)
        {
            if (!host.ClassifyStandard(source, factory.Parameters[0].GetByRefElementType()).IsImplicit)
                continue;
            if (selected is not null)
                return null;

            selected = factory;
        }

        return selected;
    }

    private static MethodSymbol? FindConstructor(StandardConversionServices host, TypeSymbol source,
        UnionCaseTypeSymbol? variant, NamedTypeSymbol target)
    {
        var constructors = target.Constructors;
        var definition = source.OriginalDefinition ?? source;
        var caseDefinition = variant?.OriginalDefinition ?? variant;
        MethodSymbol? open = null;
        foreach (var candidate in constructors)
        {
            if (candidate.IsStatic || candidate.Parameters is not [var parameter])
                continue;

            var input = parameter.Type;
            if (SymbolEqualityComparer.Default.Equals(input, source))
                return EnsureConstructedConstructor(candidate, target);

            var original = input.OriginalDefinition ?? input;
            if (open is null && (SymbolEqualityComparer.Default.Equals(original, definition) ||
                (caseDefinition is not null && SymbolEqualityComparer.Default.Equals(original, caseDefinition))) &&
                TypeArgumentsAreCompatible(source, input))
                open = candidate;
        }

        if (open is not null)
            return EnsureConstructedConstructor(open, target);

        foreach (var candidate in constructors)
        {
            if (!candidate.IsStatic && candidate.Parameters is [var parameter] &&
                host.ClassifyStandard(source, parameter.Type).IsImplicit)
                return EnsureConstructedConstructor(candidate, target);
        }

        return null;
    }

    private static MethodSymbol EnsureConstructedConstructor(MethodSymbol constructorSymbol, NamedTypeSymbol targetUnionType)
    {
        if (constructorSymbol is SubstitutedMethodSymbol or ConstructedMethodSymbol)
            return constructorSymbol;

        if (targetUnionType is not ConstructedNamedTypeSymbol constructedType)
            return constructorSymbol;

        if (constructedType.ConstructedFrom is not NamedTypeSymbol constructedDefinition)
            return constructorSymbol;

        if (constructorSymbol.ContainingType is not NamedTypeSymbol constructorContainingType)
            return constructorSymbol;

        var constructorContainingDefinition = constructorContainingType.OriginalDefinition as NamedTypeSymbol ?? constructorContainingType;
        if (!SymbolEqualityComparer.Default.Equals(constructorContainingDefinition, constructedDefinition))
            return constructorSymbol;

        return new SubstitutedMethodSymbol(constructorSymbol, constructedType);
    }

    // Returns true when, for each type argument position, at least one side is a type parameter
    // (freely compatible) or both concrete args are equal. This allows Error<E> → Result<T,E>
    // (type params) and Ok<int> → Result<int,string> (E open on source side) while blocking
    // Ok<int> → Result<(),string> (int ≠ () in the same position).
    private static bool TypeArgumentsAreCompatible(TypeSymbol sourceType, TypeSymbol destinationType)
    {
        if (sourceType is not NamedTypeSymbol sourceNamed ||
            destinationType is not NamedTypeSymbol destinationNamed)
        {
            return true;
        }

        var sourceArguments = sourceNamed.TypeArguments;
        var destinationArguments = destinationNamed.TypeArguments;

        if (sourceArguments.Length != destinationArguments.Length)
            return false;

        for (var i = 0; i < sourceArguments.Length; i++)
        {
            if (sourceArguments[i] is TypeParameterSymbol ||
                destinationArguments[i] is TypeParameterSymbol)
            {
                continue;
            }

            if (!SymbolEqualityComparer.Default.Equals(sourceArguments[i], destinationArguments[i]))
                return false;
        }

        return true;
    }
}
