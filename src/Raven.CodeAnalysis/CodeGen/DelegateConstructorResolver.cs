using System;
using System.Collections.Generic;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

// Each closed CLI delegate has one (object, native int) constructor. Keep the
// runtime type identity, including its generic owner and metadata context.
internal sealed class DelegateConstructorResolver
{
    private readonly Dictionary<Type, ConstructorInfo> _constructors = new(ReferenceEqualityComparer.Instance);
    private Type[]? _signature;

    internal ConstructorInfo Resolve(Generator host, TypeSymbol symbol, Type runtime)
    {
        if (_constructors.TryGetValue(runtime, out var cached))
            return cached;

        var constructor = symbol is NamedTypeSymbol named ? FromSymbol(host, named) : null;
        if (constructor is not null)
            constructor = Normalize(host, runtime, constructor);

        constructor ??= FromRuntime(host, runtime)
            ?? throw new InvalidOperationException($"Delegate '{runtime}' lacks the expected constructor.");
        _constructors.Add(runtime, constructor);
        return constructor;
    }

    private static ConstructorInfo? FromSymbol(Generator host, NamedTypeSymbol symbol)
    {
        var compilation = host.Compilation;
        var target = compilation.GetSpecialType(SpecialType.System_Object);
        var pointer = compilation.GetSpecialType(SpecialType.System_IntPtr);
        foreach (var constructor in symbol.Constructors)
        {
            var parameters = constructor.Parameters;
            if (constructor.MethodKind != MethodKind.Constructor || parameters.Length != 2 ||
                !SymbolEqualityComparer.Default.Equals(parameters[0].Type, target) ||
                !SymbolEqualityComparer.Default.Equals(parameters[1].Type, pointer))
                continue;

            try
            {
                return host.GetConstructorInfo(constructor);
            }
            catch (InvalidOperationException)
            {
                // Reflection can still supply the constructor for an imported delegate.
            }
        }
        return null;
    }

    private static ConstructorInfo? Normalize(Generator host, Type runtime, ConstructorInfo constructor)
    {
        // Metadata proxies already represent the closed target constructor.
        if (constructor is ProjectedDelegateConstructorInfo ||
            host.MethodGenerator.TypeGenerator.CodeGen.IsMetadataConstructorProxy(constructor))
            return constructor;

        var owner = constructor.DeclaringType;
        if (owner == runtime && !constructor.ContainsGenericParameters && !runtime.ContainsGenericParameters)
            return constructor;

        if (runtime.Assembly.IsDynamic && owner is { IsGenericTypeDefinition: true })
            return Project(runtime, constructor);

        return null;
    }

    private static ConstructorInfo? Project(Type runtime, ConstructorInfo definition)
    {
        try
        {
            return TypeBuilder.GetConstructor(runtime, definition);
        }
        catch (ArgumentException)
        {
            return null;
        }
    }

    private ConstructorInfo? FromRuntime(Generator host, Type runtime)
    {
        const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
        var signature = _signature ??=
        [
            host.ResolveClrType(host.Compilation.GetSpecialType(SpecialType.System_Object)),
            host.ResolveClrType(host.Compilation.GetSpecialType(SpecialType.System_IntPtr))
        ];

        try
        {
            if (runtime.GetConstructor(flags, null, signature, null) is { } direct)
                return direct;
        }
        catch (NotSupportedException)
        {
            // TypeBuilderInstantiation requires a lookup on its definition.
        }

        if (!runtime.IsGenericType)
            return null;

        var definition = runtime.GetGenericTypeDefinition().GetConstructor(flags, null, signature, null);
        if (definition is null)
            return null;

        foreach (var argument in runtime.GetGenericArguments())
            if (argument.HasElementType)
                return new ProjectedDelegateConstructorInfo(runtime, definition);

        return Project(runtime, definition);
    }
}
