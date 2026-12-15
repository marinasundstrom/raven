using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected bool TryClassifyTargetIteration(TypeSymbol collection, RuntimeIterationContract contract,
        out ForIterationInfo iteration, out string reason, bool async = false)
    {
        var result = FindTargetIteration(collection, contract, async);
        reason = result.Reason;
        iteration = result.Iteration ?? ForIterationInfo.ForNonGeneric(AsyncReturns.ErrorTypeSymbol);
        return result.Iteration is not null;
    }

    private (ForIterationInfo? Iteration, string Reason) FindTargetIteration(TypeSymbol collection,
        RuntimeIterationContract contract, bool asynchronous)
    {
        const string invalid = "missing or incompatible iterable/iterator declarations";
        var selected = asynchronous ? contract.Async : null;
        var iterableName = selected?.IterableTypeName ?? contract.IterableTypeName;
        var iteratorName = selected?.IteratorTypeName ?? contract.IteratorTypeName;
        var acquisition = selected?.AcquisitionMethod ?? contract.AcquisitionMethod;
        var advancement = selected?.AdvanceMethod ?? contract.AdvanceMethod;
        var currentName = selected?.CurrentProperty ?? contract.CurrentProperty;
        if (collection is not NamedTypeSymbol named || string.IsNullOrWhiteSpace(contract.AssemblyName)
            || string.IsNullOrWhiteSpace(iterableName) || string.IsNullOrWhiteSpace(iteratorName)
            || string.IsNullOrWhiteSpace(acquisition) || string.IsNullOrWhiteSpace(advancement)
            || string.IsNullOrWhiteSpace(currentName) || (asynchronous && string.IsNullOrWhiteSpace(selected?.DisposalMethod)))
            return (null, invalid);

        if (IterationInterface(iterableName, contract.AssemblyName) is not { } iterable ||
            IterationInterface(iteratorName, contract.AssemblyName) is not { } iterator)
            return (null, invalid);

        var source = UniqueIterable(named, iterable);
        if (source is null)
            return (null, "collection must implement exactly one selected iterable instantiation");
        if (source.TypeArguments.Length != 1 || iterator.Construct(source.TypeArguments[0]) is not NamedTypeSymbol cursor)
            return (null, invalid);

        var element = source.TypeArguments[0];
        if (UniqueIterationMethod(source, acquisition, cursor, false) is not { } acquire ||
            UniqueIterationMethod(cursor, advancement, null, asynchronous) is not { } advance ||
            UniqueElementGetter(cursor, currentName, element) is not { } current)
            return (null, "required acquisition, Boolean advance or element getter has an incompatible or ambiguous signature");

        if (selected is null)
            return (ForIterationInfo.ForGeneric(source, cursor, acquire, advance, current), "");

        var dispose = UniqueDisposal(cursor, selected.DisposalMethod);
        if (dispose is null)
            return (null, "asynchronous disposal must have one accessible parameterless method awaiting to void or unit");
        return (ForIterationInfo.ForAsync(element, acquire, advance, current, dispose), "");
    }

    private NamedTypeSymbol? IterationInterface(string name, string assembly)
        => AsyncReturns.GetTypeByMetadataName(name) is { TypeKind: TypeKind.Interface, Arity: 1 } type &&
            type.ContainingAssembly?.Name == assembly && IsSymbolAccessible(type) ? type : null;

    private static NamedTypeSymbol? UniqueIterable(NamedTypeSymbol receiver, NamedTypeSymbol definition)
    {
        var match = SymbolEqualityComparer.Default.Equals(receiver.OriginalDefinition, definition) ? receiver : null;
        foreach (var candidate in receiver.AllInterfaces)
        {
            if (!SymbolEqualityComparer.Default.Equals(candidate.OriginalDefinition, definition))
                continue;
            if (match is not null)
                return null;
            match = candidate;
        }
        return match;
    }

    private MethodSymbol? UniqueIterationMethod(NamedTypeSymbol owner, string name, NamedTypeSymbol? cursor, bool asynchronous)
    {
        MethodSymbol? match = null;
        foreach (var member in owner.GetMembers(name))
        {
            if (member is not MethodSymbol method || !IsCallableEnumeratorMember(method))
                continue;
            var valid = cursor is not null ? SymbolEqualityComparer.Default.Equals(method.ReturnType, cursor)
                : asynchronous ? IsAsyncMoveNextReturnType(method.ReturnType) : method.ReturnType.SpecialType == SpecialType.System_Boolean;
            if (!valid)
                continue;
            if (match is not null)
                return null;
            match = method;
        }
        return match;
    }

    private MethodSymbol? UniqueElementGetter(NamedTypeSymbol cursor, string name, TypeSymbol element)
    {
        MethodSymbol? match = null;
        foreach (var member in cursor.GetMembers(name))
        {
            if (member is not PropertySymbol { IsStatic: false, Parameters.IsEmpty: true, GetMethod: { } getter } property ||
                !IsCallableEnumeratorMember(getter) || !IsSymbolAccessible(property) ||
                !SymbolEqualityComparer.Default.Equals(property.Type, element))
                continue;
            if (match is not null)
                return null;
            match = getter;
        }
        return match;
    }

    private MethodSymbol? UniqueDisposal(NamedTypeSymbol cursor, string name)
    {
        MethodSymbol? match = null;
        var inherited = cursor.AllInterfaces;
        // Visit the cursor first, then its interfaces. A shared inherited method counts once.
        for (var i = -1; i < inherited.Length; i++)
        {
            var owner = i < 0 ? cursor : inherited[i];
            foreach (var member in owner.GetMembers(name))
            {
                if (member is not MethodSymbol method || !IsCallableEnumeratorMember(method) ||
                    !AwaitablePattern.TryFind(method.ReturnType, IsSymbolAccessible, out var pattern, out _, out _) ||
                    pattern.GetResultMethod.ReturnType.SpecialType is not (SpecialType.System_Void or SpecialType.System_Unit))
                    continue;
                if (match is not null && !SymbolEqualityComparer.Default.Equals(match, method))
                    return null;
                match = method;
            }
        }
        return match;
    }
}
