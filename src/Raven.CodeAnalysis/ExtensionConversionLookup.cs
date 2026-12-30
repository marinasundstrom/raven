using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface ExtensionConversionServices : TypeInferenceServices
{
    IEnumerable<NamedTypeSymbol> GetExtensionConversionContainers();
}

internal sealed class ExtensionConversionLookup
{
    private readonly record struct Entry(MethodSymbol Method, TypeSymbol Receiver);

    private sealed class Snapshot(ImmutableArray<Entry> operators)
    {
        internal ImmutableArray<Entry> Operators { get; } = operators;
    }

    [ThreadStatic]
    private static HashSet<ExtensionConversionLookup>? _active;

    private Snapshot? _published;

    internal bool IsDiscovering => _active?.Contains(this) == true;

    internal IEnumerable<MethodSymbol> Candidates(ExtensionConversionServices host, TypeSymbol source, TypeSymbol destination,
        bool declarationsComplete)
    {
        var operators = GetOperators(host, declarationsComplete);
        if (operators.IsDefaultOrEmpty)
            yield break;

        var sourceUnion = source.TryGetUnionCase()?.Union;
        var destinationUnion = destination.TryGetUnionCase()?.Union;
        foreach (var entry in operators)
        {
            var method = entry.Method;
            var definition = method.OriginalDefinition ?? method;
            if (definition.TypeParameters.IsDefaultOrEmpty && definition.ContainingType?.IsGenericType != true)
            {
                yield return method;
                continue;
            }

            var constructed = Construct(host, entry, source) ?? Construct(host, entry, destination) ??
                Construct(host, entry, sourceUnion) ?? Construct(host, entry, destinationUnion);
            if (constructed is not null)
                yield return constructed;
            else if (!IsOpen(method))
                yield return method;
        }
    }

    private ImmutableArray<Entry> GetOperators(ExtensionConversionServices host, bool declarationsComplete)
    {
        if (Volatile.Read(ref _published) is { } snapshot)
            return snapshot.Operators;

        // Recursive binding skips this lookup. Other threads may build independently.
        var active = _active ??= new HashSet<ExtensionConversionLookup>();
        if (!active.Add(this))
            return [];

        try
        {
            var builder = ImmutableArray.CreateBuilder<Entry>();
            foreach (var container in host.GetExtensionConversionContainers())
            {
                Collect(container, "op_Implicit", builder);
                Collect(container, "op_Explicit", builder);
            }
            var operators = builder.ToImmutable();
            if (!declarationsComplete)
                return operators;

            var created = new Snapshot(operators);
            return (Interlocked.CompareExchange(ref _published, created, null) ?? created).Operators;
        }
        finally
        {
            active.Remove(this);
        }
    }

    private static void Collect(NamedTypeSymbol container, string name, ImmutableArray<Entry>.Builder builder)
    {
        foreach (var member in container.GetMembers(name))
        {
            if (member is MethodSymbol { MethodKind: MethodKind.Conversion } method && Receiver(method) is { } receiver)
                builder.Add(new Entry(method, receiver));
        }
    }

    private static TypeSymbol? Receiver(MethodSymbol method)
    {
        try
        {
            return method.GetExtensionReceiverType();
        }
        catch (InvalidOperationException)
        {
            return null;
        }
    }

    private static bool IsOpen(MethodSymbol method)
    {
        if (!method.TypeParameters.IsDefaultOrEmpty)
            return true;
        if (method.ContainingType is not NamedTypeSymbol { IsGenericType: true } owner)
            return false;
        if (owner.TypeArguments.IsDefaultOrEmpty)
            return !owner.TypeParameters.IsDefaultOrEmpty;
        foreach (var argument in owner.TypeArguments)
        {
            if (argument is TypeParameterSymbol)
                return true;
        }
        return false;
    }

    private static MethodSymbol? Construct(TypeInferenceServices host, Entry entry, TypeSymbol? receiver)
    {
        if (receiver is null || receiver.TypeKind == TypeKind.Error)
            return null;

        var bindings = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        if (!new ExtensionReceiverInference(host, false).TryUnify(entry.Receiver, receiver, bindings))
            return null;

        var method = entry.Method;
        var definition = method.OriginalDefinition ?? method;
        var owner = definition.ContainingType;
        var container = owner?.ConstructedFrom as NamedTypeSymbol ?? owner;
        if (!definition.TypeParameters.IsDefaultOrEmpty)
        {
            if (Arguments(definition.TypeParameters, bindings, true) is not { } arguments)
                return null;
            if (container is { IsGenericType: true } && !container.TypeParameters.IsDefaultOrEmpty)
            {
                foreach (var parameter in container.TypeParameters)
                {
                    if (!bindings.TryGetValue(parameter, out var argument) || !argument.SatisfiesConstraints(parameter))
                        return null;
                }
            }
            return definition.Construct(arguments);
        }

        if (container is null)
            return null;
        if (!container.IsGenericType || container.TypeParameters.IsDefaultOrEmpty)
            return method;
        if (Arguments(container.TypeParameters, bindings, false) is not { } typeArguments ||
            container.Construct(typeArguments) is not NamedTypeSymbol constructed)
            return null;

        foreach (var member in constructed.GetMembers(method.Name))
        {
            if (member is MethodSymbol candidate && SymbolEqualityComparer.Default.Equals(candidate.OriginalDefinition ?? candidate, definition))
                return candidate;
        }
        return null;
    }

    private static TypeSymbol[]? Arguments(ImmutableArray<TypeParameterSymbol> parameters,
        Dictionary<TypeParameterSymbol, TypeSymbol> bindings, bool allowMethodFallback)
    {
        var arguments = new TypeSymbol[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            if (Substitute(parameter, bindings, allowMethodFallback) is not { } argument ||
                !argument.SatisfiesConstraints(parameter))
                return null;
            arguments[i] = argument;
        }
        return arguments;
    }

    private static TypeSymbol? Substitute(TypeParameterSymbol parameter, Dictionary<TypeParameterSymbol, TypeSymbol> bindings,
        bool allowMethodFallback)
    {
        if (bindings.TryGetValue(parameter, out var argument))
            return argument;
        if (allowMethodFallback)
        {
            foreach (var pair in bindings)
            {
                if (pair.Key.Ordinal == parameter.Ordinal && pair.Key.Name == parameter.Name)
                    return pair.Value;
            }
        }
        return null;
    }
}
