using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class RuntimeGenericBindings
{
    private readonly Dictionary<RuntimeTypeParameterKey, Stack<Type>> _stacks = new();
    private readonly HashSet<GenericTypeParameterBuilder> _constrained = new();

    public ImmutableDictionary<RuntimeTypeParameterKey, GenericSlot> Aliases { get; private set; } =
        ImmutableDictionary<RuntimeTypeParameterKey, GenericSlot>.Empty;

    public Stack<Type>? GetStack(TypeParameterSymbol parameter)
        => _stacks.GetValueOrDefault(RuntimeTypeParameterKey.Create(parameter));

    public void Set(TypeParameterSymbol parameter, Type type)
    {
        var key = RuntimeTypeParameterKey.Create(parameter);
        var stack = GetOrCreate(key);
        stack.Clear();
        stack.Push(type);
        UpdateAlias(key, type);
    }

    public void RegisterBuilder(TypeParameterSymbol parameter, GenericTypeParameterBuilder builder)
    {
        var key = RuntimeTypeParameterKey.Create(parameter);
        var stack = GetOrCreate(key);
        if (!stack.TryPeek(out var current) || !ReferenceEquals(current, builder))
        {
            stack.Push(builder);
            UpdateAlias(key, builder);
        }
    }

    public bool TryBeginConstraints(GenericTypeParameterBuilder builder) => _constrained.Add(builder);

    public void RegisterAliases(ImmutableArray<TypeParameterSymbol> parameters, Type[] types)
    {
        if (parameters.Length != types.Length)
            throw new ArgumentException("Each generic parameter must have a runtime alias.");

        // Each scope owns one entry even when it repeats the enclosing alias.
        for (var i = 0; i < parameters.Length; i++)
        {
            var key = RuntimeTypeParameterKey.Create(parameters[i]);
            GetOrCreate(key).Push(types[i]);
            UpdateAlias(key, types[i]);
        }
    }

    public IDisposable PushAliases(ImmutableArray<TypeParameterSymbol> parameters, Type[] types)
    {
        RegisterAliases(parameters, types);
        return new AliasScope(this, parameters);
    }

    private sealed class AliasScope(RuntimeGenericBindings bindings, ImmutableArray<TypeParameterSymbol> parameters) : IDisposable
    {
        private bool _disposed;

        public void Dispose()
        {
            if (_disposed)
                return;

            _disposed = true;
            bindings.Pop(parameters);
        }
    }

    public void Pop(ImmutableArray<TypeParameterSymbol> parameters)
    {
        if (parameters.IsDefaultOrEmpty)
            return;

        foreach (var parameter in parameters)
        {
            var key = RuntimeTypeParameterKey.Create(parameter);
            if (_stacks.TryGetValue(key, out var stack) && stack.TryPop(out _))
                UpdateAlias(key, stack.TryPeek(out var next) ? next : null);
        }
    }

    private Stack<Type> GetOrCreate(RuntimeTypeParameterKey key)
    {
        if (!_stacks.TryGetValue(key, out var stack))
        {
            stack = new Stack<Type>();
            _stacks[key] = stack;
        }

        return stack;
    }

    private void UpdateAlias(RuntimeTypeParameterKey key, Type? type)
    {
        if (type is { IsGenericParameter: true } &&
            (key.Ordinal != type.GenericParameterPosition ||
             (key.OwnerKind == TypeParameterOwnerKind.Method) != type.IsGenericMethodParameter))
        {
            Aliases = Aliases.SetItem(key, new GenericSlot(type.IsGenericMethodParameter, type.GenericParameterPosition));
        }
        else if (!Aliases.IsEmpty)
        {
            Aliases = Aliases.Remove(key);
        }
    }
}
