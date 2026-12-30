using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal interface ConstructorAccessibility
{
    bool IsConstructorAccessible(MethodSymbol constructor);
}

internal static class ConstructorCandidateLookup
{
    // Keep an entirely inaccessible group for the normal constructor diagnostic.
    internal static ImmutableArray<MethodSymbol> ForBinding(ConstructorAccessibility binder, ImmutableArray<MethodSymbol> constructors)
    {
        if (constructors.IsDefaultOrEmpty || constructors.Length == 1)
            return constructors;

        ImmutableArray<MethodSymbol>.Builder? visible = null;
        for (var index = 0; index < constructors.Length; index++)
        {
            var constructor = constructors[index];
            if (constructor.DeclaredAccessibility is Accessibility.Public or Accessibility.NotApplicable ||
                binder.IsConstructorAccessible(constructor))
            {
                visible?.Add(constructor);
            }
            else if (visible is null)
            {
                visible = ImmutableArray.CreateBuilder<MethodSymbol>(constructors.Length - 1);
                visible.AddRange(constructors, index);
            }
        }

        return visible is { Count: > 0 } ? visible.DrainToImmutable() : constructors;
    }
}
