using System.Collections.Generic;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract BoundExpression CreateOptionalArgument(ParameterSymbol parameter);

    // Selected runtime contracts are resolved before entering the .NET pattern lookup.
    protected ForIterationInfo? FindDotNetEnumerator(TypeSymbol type, bool asynchronous)
        => type is TypeParameterSymbol parameter
            ? FindConstrainedEnumerator(parameter, asynchronous, new HashSet<TypeParameterSymbol>())
            : type is NamedTypeSymbol named ? FindNamedEnumerator(named, asynchronous) : null;

    private ForIterationInfo? FindConstrainedEnumerator(TypeParameterSymbol parameter, bool asynchronous,
        HashSet<TypeParameterSymbol> visited)
    {
        if (!visited.Add(parameter))
            return null;

        foreach (var constraint in parameter.ConstraintTypes)
        {
            var result = constraint switch
            {
                TypeParameterSymbol nested => FindConstrainedEnumerator(nested, asynchronous, visited),
                NamedTypeSymbol named => FindNamedEnumerator(named, asynchronous),
                _ => null
            };
            if (result is not null)
                return result;
        }
        return null;
    }

    private ForIterationInfo? FindNamedEnumerator(NamedTypeSymbol type, bool asynchronous)
    {
        if (asynchronous)
        {
            if (FindAsyncFactory(type, null) is { } direct)
                return direct;
            foreach (var contract in type.AllInterfaces)
            {
                if (contract.TypeArguments.Length == 1 && IteratorAnalysis.Kind(contract) == IteratorMethodKind.AsyncEnumerable)
                    return FindAsyncFactory(contract, contract.TypeArguments[0]);
            }
            return null;
        }

        var standard = IsGenericEnumerable(type) || type.SpecialType == SpecialType.System_Collections_IEnumerable;
        if (standard && FindInterfaceFactory(type) is { } known)
            return known;

        if (FindSyncFactory(type, fromInterface: false) is { } instance)
            return instance;

        ForIterationInfo? fallback = null;
        foreach (var extension in LookupExtensionMethods("GetEnumerator", type))
        {
            if (!extension.IsExtensionMethod || extension.Parameters.Length != 1 || !IsSymbolAccessible(extension))
                continue;
            var candidate = BindSyncFactory(extension, null);
            if (candidate is null)
                continue;
            if (candidate.ElementType.SpecialType != SpecialType.System_Object)
                return candidate;
            fallback ??= candidate;
        }
        return fallback ?? (standard ? null : FindInterfaceFactory(type));
    }

    private ForIterationInfo? FindInterfaceFactory(NamedTypeSymbol type)
    {
        if (type.TypeArguments.Length == 1 && IsGenericEnumerable(type) && FindSyncFactory(type, true) is { } own)
            return own;

        NamedTypeSymbol? nonGeneric = type.SpecialType == SpecialType.System_Collections_IEnumerable ? type : null;
        foreach (var contract in type.AllInterfaces)
        {
            if (contract.SpecialType == SpecialType.System_Collections_IEnumerable)
                nonGeneric ??= contract;
            else if (contract.TypeArguments.Length == 1 && IsGenericEnumerable(contract) &&
                FindSyncFactory(contract, true) is { } generic)
                return generic;
        }
        return nonGeneric is null ? null : FindSyncFactory(nonGeneric, true);
    }

    private static bool IsGenericEnumerable(NamedTypeSymbol type)
    {
        if (type.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T)
            return true;
        var definition = type.OriginalDefinition as NamedTypeSymbol ?? type.ConstructedFrom as NamedTypeSymbol ?? type;
        return definition.MetadataName == "IEnumerable`1" && definition.ContainingNamespace is
        {
            Name: "Generic",
            ContainingNamespace: { Name: "Collections", ContainingNamespace: { Name: "System", ContainingNamespace.IsGlobalNamespace: true } }
        };
    }

    private ForIterationInfo? FindSyncFactory(NamedTypeSymbol type, bool fromInterface)
    {
        ForIterationInfo? fallback = null;
        foreach (var member in type.GetMembers("GetEnumerator"))
        {
            if (member is not MethodSymbol method || !IsCallableEnumeratorMember(method))
                continue;
            var candidate = BindSyncFactory(method, fromInterface ? type : null);
            if (candidate is null)
                continue;
            if (candidate.ElementType.SpecialType != SpecialType.System_Object)
                return candidate;
            fallback ??= candidate;
        }
        return fallback;
    }

    private ForIterationInfo? BindSyncFactory(MethodSymbol method, NamedTypeSymbol? contract)
    {
        var (advance, getter, _) = ResolveEnumeratorMembers(method.ReturnType, false);
        if (advance is null || getter is null)
            return null;
        if (contract is not null && contract.TypeArguments.Length == 1 &&
            contract.TypeArguments[0].TypeKind != TypeKind.Error && method.ReturnType is NamedTypeSymbol cursor)
            return ForIterationInfo.ForGeneric(contract, cursor, method, advance, getter);

        return contract is not null || getter.ReturnType.SpecialType == SpecialType.System_Object
            ? ForIterationInfo.ForNonGeneric(getter.ReturnType, method, advance, getter)
            : new ForIterationInfo(ForIterationKind.Generic, getter.ReturnType,
                GetEnumeratorMethod: method, MoveNextMethod: advance, CurrentGetter: getter);
    }

    private ForIterationInfo? FindAsyncFactory(NamedTypeSymbol type, TypeSymbol? element)
    {
        var members = type.GetMembers("GetAsyncEnumerator");
        // Resolve exact calls before considering candidates that require defaults.
        foreach (var member in members)
        {
            if (member is MethodSymbol method && IsCallableEnumeratorMember(method) &&
                BindAsyncFactory(method, element) is { } exact)
                return exact;
        }
        foreach (var member in members)
        {
            if (member is not MethodSymbol { IsStatic: false, IsGenericMethod: false } method ||
                method.Parameters.IsEmpty || !IsSymbolAccessible(method))
                continue;
            if (AllOptional(method.Parameters) && BindAsyncFactory(method, element) is { } result)
                return result;
        }
        return null;
    }

    private static bool AllOptional(ImmutableArray<ParameterSymbol> parameters)
    {
        foreach (var parameter in parameters)
        {
            if (!parameter.IsOptional)
                return false;
        }
        return true;
    }

    private ForIterationInfo? BindAsyncFactory(MethodSymbol method, TypeSymbol? element)
    {
        var (advance, getter, dispose) = ResolveEnumeratorMembers(method.ReturnType, true);
        if (advance is null || getter is null)
            return null;
        var parameters = method.Parameters;
        ImmutableArray<BoundExpression> arguments = default;
        if (!parameters.IsEmpty)
        {
            var builder = ImmutableArray.CreateBuilder<BoundExpression>(parameters.Length);
            foreach (var parameter in parameters)
            {
                builder.Add(parameter.HasExplicitDefaultValue
                    ? CreateOptionalArgument(parameter)
                    : new BoundDefaultValueExpression(parameter.Type));
            }
            arguments = builder.MoveToImmutable();
        }
        return ForIterationInfo.ForAsync(element ?? getter.ReturnType, method, advance, getter, dispose, arguments);
    }
}
