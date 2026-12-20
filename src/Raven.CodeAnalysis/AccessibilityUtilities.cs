using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class AccessibilityUtilities
{
    public static string GetDisplayText(Accessibility accessibility)
    {
        return accessibility switch
        {
            Accessibility.ProtectedAndProtected => "protected",
            Accessibility.ProtectedOrInternal => "protected internal",
            Accessibility.ProtectedAndInternal => "private protected",
            _ => accessibility.ToString().ToLowerInvariant(),
        };
    }

    public static Accessibility DetermineAccessibility(
        IEnumerable<SyntaxToken> modifiers,
        Accessibility defaultAccessibility)
    {
        var hasPrivate = false;
        var hasProtected = false;
        var hasInternal = false;

        foreach (var modifier in modifiers)
        {
            switch (modifier.Kind)
            {
                case SyntaxKind.PublicKeyword:
                    return Accessibility.Public;
                case SyntaxKind.PrivateKeyword:
                    hasPrivate = true;
                    break;
                case SyntaxKind.ProtectedKeyword:
                    hasProtected = true;
                    break;
                case SyntaxKind.InternalKeyword:
                    hasInternal = true;
                    break;
            }
        }

        if (hasProtected)
        {
            if (hasPrivate)
                return Accessibility.ProtectedAndInternal;
            return hasInternal ? Accessibility.ProtectedOrInternal : Accessibility.ProtectedAndProtected;
        }

        if (hasInternal)
            return Accessibility.Internal;

        return hasPrivate ? Accessibility.Private : defaultAccessibility;
    }

    public static bool HasFileScopeModifier(IEnumerable<SyntaxToken> modifiers)
        => modifiers.Any(static modifier => modifier.Kind == SyntaxKind.FileprivateKeyword);

    public static Accessibility GetDefaultTypeAccessibility(Symbol? containingSymbol)
        => containingSymbol is NamedTypeSymbol ? Accessibility.Public : Accessibility.Internal;

    public static bool IsAccessible(Symbol? symbol, Symbol? within, string? withinFilePath = null)
    {
        if (symbol is null)
            return true;

        if (symbol is SymbolBase sourceSymbol &&
            sourceSymbol.IsFileScoped &&
            !sourceSymbol.IsAccessibleFromFile(withinFilePath))
        {
            return false;
        }

        return symbol.DeclaredAccessibility switch
        {
            Accessibility.Public => true,
            Accessibility.NotApplicable => true,
            Accessibility.Private => IsAccessibleFromPrivateScope(symbol, within),
            Accessibility.Internal => IsAccessibleFromInternalScope(symbol, within),
            Accessibility.ProtectedAndProtected => IsAccessibleFromProtectedScope(symbol, within),
            Accessibility.ProtectedOrInternal =>
                IsAccessibleFromProtectedScope(symbol, within) ||
                IsAccessibleFromInternalScope(symbol, within),
            Accessibility.ProtectedAndInternal =>
                IsAccessibleFromProtectedScope(symbol, within) &&
                IsAccessibleFromInternalScope(symbol, within),
            _ => true,
        };
    }

    private static bool IsAccessibleFromPrivateScope(Symbol symbol, Symbol? within)
    {
        var owner = symbol.ContainingType;
        var container = symbol.ContainingSymbol;
        for (var scope = within; scope is not null; scope = scope.ContainingSymbol)
        {
            if (SymbolEqualityComparer.Default.Equals(scope, symbol) ||
                (owner is not null && SymbolEqualityComparer.Default.Equals(scope, owner)) ||
                (container is not null && SymbolEqualityComparer.Default.Equals(scope, container)))
                return true;
        }

        return false;
    }

    private static bool IsAccessibleFromInternalScope(Symbol symbol, Symbol? within)
    {
        if (symbol.ContainingAssembly is not { } declaring || GetContainingAssembly(within) is not { } requesting)
            return true;

        return SymbolEqualityComparer.Default.Equals(declaring, requesting) || FriendAssemblyAccess.IsGranted(declaring, requesting);
    }

    private static AssemblySymbol? GetContainingAssembly(Symbol? symbol)
    {
        for (var scope = symbol; scope is not null; scope = scope.ContainingSymbol)
        {
            if (scope is AssemblySymbol assembly)
                return assembly;
            if (scope.ContainingAssembly is { } owner)
                return owner;
        }

        return null;
    }

    private static bool IsAccessibleFromProtectedScope(Symbol symbol, Symbol? within)
    {
        if (symbol.ContainingType is not { } container)
            return false;

        for (var scope = within; scope is not null; scope = scope.ContainingSymbol)
        {
            if (scope is NamedTypeSymbol type && IsTypeOrDerivedFrom(type, container))
                return true;
        }

        return false;
    }

    private static bool IsTypeOrDerivedFrom(NamedTypeSymbol derived, NamedTypeSymbol potentialBase)
    {
        if (potentialBase.TypeKind == TypeKind.Interface)
        {
            foreach (var contract in derived.AllInterfaces)
            {
                if (SymbolEqualityComparer.Default.Equals(contract, potentialBase))
                    return true;
            }
        }

        for (var current = derived; current is not null; current = current.BaseType)
        {
            if (SymbolEqualityComparer.Default.Equals(current, potentialBase))
                return true;
        }

        return false;
    }

    public static bool IsTypeLessAccessibleThan(TypeSymbol? type, Accessibility requiredAccessibility)
        => GetLessAccessibleConstituentTypes(type, requiredAccessibility).Count != 0;

    public static IReadOnlyList<TypeSymbol> GetLessAccessibleConstituentTypes(
        TypeSymbol? type,
        Accessibility requiredAccessibility)
    {
        if (type is null || type.TypeKind == TypeKind.Error || requiredAccessibility == Accessibility.Private)
            return [];

        var visited = new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance);
        var inaccessible = new List<TypeSymbol>();
        AddLessAccessibleConstituentTypes(type, NormalizeAccessibility(requiredAccessibility), visited, inaccessible);
        return inaccessible;
    }

    private static void AddLessAccessibleConstituentTypes(TypeSymbol type, Accessibility required,
        HashSet<TypeSymbol> visited, List<TypeSymbol> inaccessible)
    {
        if (!visited.Add(type) || type.TypeKind == TypeKind.Error)
            return;

        if (type is FunctionReturnTypeSymbol projection)
        {
            AddLessAccessibleConstituentTypes(projection.FunctionType, required, visited, inaccessible);
            return;
        }

        if (type is StructuralFunctionTypeSymbol function)
        {
            foreach (var component in function.ParameterTypes)
                AddLessAccessibleConstituentTypes(component, required, visited, inaccessible);
            AddLessAccessibleConstituentTypes(function.ReturnType, required, visited, inaccessible);
            return;
        }

        if (!IsAtLeastAsAccessibleAs(NormalizeAccessibility(type.DeclaredAccessibility), required))
            inaccessible.Add(type);

        if (type.ContainingType is { } container)
            AddLessAccessibleConstituentTypes(container, required, visited, inaccessible);

        TypeSymbol? wrapped = type switch
        {
            ArrayTypeSymbol array => array.ElementType,
            PointerTypeSymbol pointer => pointer.PointedAtType,
            AddressTypeSymbol address => address.ReferencedType,
            NullableTypeSymbol nullable => nullable.UnderlyingType,
            RefTypeSymbol reference => reference.ElementType,
            _ => null,
        };
        if (wrapped is not null)
            AddLessAccessibleConstituentTypes(wrapped, required, visited, inaccessible);

        if (type is NamedTypeSymbol named && named.TypeArguments is { IsDefaultOrEmpty: false } arguments)
        {
            foreach (var argument in arguments)
                AddLessAccessibleConstituentTypes(argument, required, visited, inaccessible);
        }
    }

    public static Accessibility GetEffectiveAccessibility(Accessibility accessibility, NamedTypeSymbol? containingType)
    {
        var effectiveAccessibility = NormalizeAccessibility(accessibility);

        for (var current = containingType; current is not null; current = current.ContainingType)
        {
            var currentAccessibility = NormalizeAccessibility(current.DeclaredAccessibility);
            effectiveAccessibility = Intersect(effectiveAccessibility, currentAccessibility);
        }

        return effectiveAccessibility;
    }

    private static Accessibility Intersect(Accessibility first, Accessibility second)
    {
        if (first == second || second == Accessibility.Public)
            return first;

        if (first == Accessibility.Public)
            return second;

        if (first == Accessibility.Private || second == Accessibility.Private)
            return Accessibility.Private;

        if (first == Accessibility.ProtectedOrInternal)
            return second;

        if (second == Accessibility.ProtectedOrInternal)
            return first;

        // Protected and internal overlap only within private protected scope.
        return Accessibility.ProtectedAndInternal;
    }

    private static Accessibility NormalizeAccessibility(Accessibility accessibility)
    {
        if (accessibility == Accessibility.NotApplicable)
            return Accessibility.Public;

        return accessibility;
    }

    private static bool IsAtLeastAsAccessibleAs(Accessibility candidate, Accessibility required)
    {
        return required switch
        {
            Accessibility.Private => true,
            Accessibility.ProtectedAndInternal => candidate != Accessibility.Private,
            Accessibility.ProtectedAndProtected => candidate is Accessibility.Public
                or Accessibility.ProtectedAndProtected
                or Accessibility.ProtectedOrInternal,
            Accessibility.Internal => candidate is Accessibility.Public
                or Accessibility.Internal
                or Accessibility.ProtectedOrInternal,
            Accessibility.ProtectedOrInternal => candidate is Accessibility.Public
                or Accessibility.ProtectedOrInternal,
            _ => candidate == Accessibility.Public,
        };
    }
}
