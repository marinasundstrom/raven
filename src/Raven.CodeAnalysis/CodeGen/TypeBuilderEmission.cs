using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class TypeBuilderEmission(CodeGenerator host)
{
    private readonly Dictionary<TypeSymbol, TypeGenerator> _generators = new(SymbolEqualityComparer.Default);
    private Dictionary<string, (TypeGenerator First, List<TypeGenerator>? Others)>? _byMetadataName;

    internal IEnumerable<TypeGenerator> Generators => _generators.Values;

    internal static TypeSymbol Definition(TypeSymbol type)
        => type is NamedTypeSymbol { IsGenericType: true, ConstructedFrom: NamedTypeSymbol definition }
            ? definition : type;

    internal TypeGenerator GetOrCreate(TypeSymbol type)
    {
        var definition = Definition(type);
        if (!_generators.TryGetValue(definition, out var generator))
        {
            generator = new TypeGenerator(host, definition);
            _generators.Add(definition, generator);
            if (_byMetadataName is not null)
                Index(_byMetadataName, generator);
        }
        return generator;
    }

    internal Type? GetTypeBuilder(NamedTypeSymbol symbol)
    {
        var generator = _generators[symbol];
        return generator.Type ?? generator.TypeBuilder;
    }

    internal Type? EnsureRuntimeType(NamedTypeSymbol symbol)
    {
        var type = ResolveRuntimeType(symbol);
        if (type is not null || !_generators.TryGetValue(Definition(symbol), out var generator))
            return type;

        if (generator.TypeBuilder is null && generator.Type is null)
            generator.DefineTypeBuilder();
        return ResolveRuntimeType(symbol);
    }

    internal Type? ResolveRuntimeType(NamedTypeSymbol symbol)
    {
        if (symbol is ConstructedNamedTypeSymbol constructed &&
            constructed.ConstructedFrom is NamedTypeSymbol definition &&
            !SymbolEqualityComparer.Default.Equals(constructed, definition) &&
            ResolveRuntimeType(definition) is { } open)
        {
            if (!open.IsGenericTypeDefinition && !open.ContainsGenericParameters)
                return open;

            var arguments = constructed.TypeArguments;
            if (arguments.IsEmpty)
                return open;

            var types = new Type[arguments.Length];
            for (var i = 0; i < arguments.Length; i++)
                types[i] = TypeSymbolExtensionsForCodeGen.GetClrType(arguments[i], host);
            return open.MakeGenericType(types);
        }

        var key = Definition(symbol);
        if (_generators.TryGetValue(key, out var exact) && (exact.TypeBuilder ?? exact.Type) is { } type)
            return type;

        // Synthesized symbols can be recreated between phases. Index owners,
        // not builders, so later definitions are visible even after a miss.
        var index = _byMetadataName ??= BuildMetadataIndex();
        if (!index.TryGetValue(key.ToFullyQualifiedMetadataName(), out var group))
            return null;

        var first = group.First.TypeBuilder ?? group.First.Type;
        if (first is not null || group.Others is null)
            return first;

        foreach (var other in group.Others)
            if ((other.TypeBuilder ?? other.Type) is { } available)
                return available;
        return null;
    }

    private Dictionary<string, (TypeGenerator First, List<TypeGenerator>? Others)> BuildMetadataIndex()
    {
        var index = new Dictionary<string, (TypeGenerator, List<TypeGenerator>?)>(_generators.Count, StringComparer.Ordinal);
        foreach (var generator in _generators.Values)
            Index(index, generator);
        return index;
    }

    private static void Index(Dictionary<string, (TypeGenerator First, List<TypeGenerator>? Others)> index, TypeGenerator generator)
    {
        var name = generator.TypeSymbol.ToFullyQualifiedMetadataName();
        if (!index.TryGetValue(name, out var group))
            index.Add(name, (generator, null));
        else if (group.Others is null)
            index[name] = (group.First, [generator]);
        else
            group.Others.Add(generator);
    }

    internal void DefineTypes()
    {
        PrintDebug("Defining type builders...");
        var compilation = host.Compilation;
        var extensions = BodyLoweringPreparation.Prepare(compilation);
        var roots = new List<TypeSymbol>();
        foreach (var type in compilation.Module.GlobalNamespace.GetAllTypesRecursive())
            if (type.DeclaringSyntaxReferences.Length > 0)
                roots.Add(type);

        var declaredCount = roots.Count;
        if (extensions is not null)
        {
            foreach (var (model, declaration) in extensions)
                if (model.GetDeclaredSymbol(declaration) is TypeSymbol type && type.DeclaringSyntaxReferences.Length > 0)
                    roots.Add(type);
        }

        for (var i = 0; i < declaredCount; i++)
            if (roots[i] is UnionSymbol union)
                foreach (var item in union.DeclaredCaseTypes)
                    if (item.DeclaringSyntaxReferences.Length > 0)
                        roots.Add(item);

        // Register companions between cases and state machines. They are not
        // independent roots for the dependency walk.
        foreach (var type in roots)
            GetOrCreate(type);
        for (var i = 0; i < declaredCount; i++)
            if (roots[i] is SourceUnionSymbol { CompanionType: { } companion })
                GetOrCreate(companion);

        var firstSynthesized = roots.Count;
        roots.AddRange(compilation.GetSynthesizedAsyncStateMachineTypes());
        roots.AddRange(compilation.GetSynthesizedDelegateTypes());
        roots.AddRange(compilation.GetSynthesizedIteratorTypes());
        for (var i = firstSynthesized; i < roots.Count; i++)
            GetOrCreate(roots[i]);

        // Register all owners before walking edges. Mark on entry so recursive
        // generic arguments cannot cause a second definition.
        var seen = new HashSet<TypeSymbol>(SymbolEqualityComparer.Default);
        foreach (var type in roots)
            Define(type, seen);
    }

    private void Define(TypeSymbol type, HashSet<TypeSymbol> seen)
    {
        var definition = Definition(type);
        if (!seen.Add(definition) || !_generators.TryGetValue(definition, out var generator))
            return;

        if (generator.TypeBuilder is null && generator.Type is null && type is NamedTypeSymbol named)
        {
            if (named.BaseType is { } parent)
                Visit(parent, seen);
            foreach (var contract in named.Interfaces)
                Visit(contract, seen);
            foreach (var argument in named.TypeArguments)
                Visit(argument, seen);
        }

        if (generator.TypeBuilder is null)
        {
            if (CodeGenFlags.PrintDebug)
                PrintDebug($"Defining type builder for {definition.ToDisplayString()}");
            generator.DefineTypeBuilder();
        }
    }

    private void Visit(TypeSymbol type, HashSet<TypeSymbol> seen)
    {
        if (type.IsAlias && type is AliasSymbol { UnderlyingSymbol: TypeSymbol alias })
        {
            Visit(alias, seen);
            return;
        }

        switch (type)
        {
            case TupleTypeSymbol tuple:
                foreach (var element in tuple.TupleElements)
                    Visit(element.Type, seen);
                break;
            case NamedTypeSymbol named:
                var definition = Definition(named);
                if (definition.DeclaringSyntaxReferences.Length > 0)
                    Define(definition, seen);
                var arguments = named.TypeArguments;
                if (!arguments.IsDefaultOrEmpty)
                    foreach (var argument in arguments)
                        Visit(argument, seen);
                break;
            case ArrayTypeSymbol array:
                Visit(array.ElementType, seen);
                break;
            case RefTypeSymbol reference:
                Visit(reference.ElementType, seen);
                break;
            case PointerTypeSymbol pointer:
                Visit(pointer.PointedAtType, seen);
                break;
            case NullableTypeSymbol nullable:
                Visit(nullable.UnderlyingType, seen);
                break;
            case LiteralTypeSymbol literal:
                Visit(literal.UnderlyingType, seen);
                break;
        }
    }

    internal void ApplyDeferredTypeBuilderAttributes()
    {
        foreach (var generator in _generators.Values.ToArray())
            generator.ApplyDeferredTypeBuilderAttributes();
    }

    internal void DefineMemberBuilders()
    {
        PrintDebug("Defining member builders for all types.");
        var owners = _generators.Values.ToArray();
        // A derived interface can require a slot on a non-virtual base member.
        foreach (var owner in owners)
            owner.PrepareInheritedInterfaceSlots();
        foreach (var owner in owners)
            owner.DefineMemberBuilders();

        PrintDebug("Completing interface implementations for all types.");
        foreach (var owner in _generators.Values.ToArray())
            owner.CompleteInterfaceImplementations();
    }

    internal void EmitMemberILBodies()
    {
        PrintDebug("Emitting IL bodies for members.");
        foreach (var generator in _generators.Values.ToArray())
            generator.EmitMemberILBodies();
    }

    internal void CreateTypes()
    {
        PrintDebug("Creating runtime types.");
        foreach (var generator in _generators.Values.OrderBy(static owner => Depth(owner.TypeSymbol)))
            generator.CreateType();
    }

    private static int Depth(TypeSymbol type)
    {
        var depth = 0;
        var current = (type as NamedTypeSymbol)?.ContainingType;
        while (current is not null)
        {
            depth++;
            current = current.ContainingType;
        }
        return depth;
    }

    internal void CompleteDeferredTypes()
    {
        foreach (var machine in host.Compilation.GetSynthesizedAsyncStateMachineTypes().ToArray())
        {
            var generator = GetOrCreate(machine);
            if (generator.TypeBuilder is null)
                generator.DefineTypeBuilder();
            if (generator.TypeBuilder is { } builder && !builder.IsCreated())
                generator.CreateType();
        }

        // Creating a type may register more owners. Snapshot only unfinished work.
        List<TypeGenerator>? pending = null;
        foreach (var generator in _generators.Values)
            if (generator.TypeBuilder is { } builder && !builder.IsCreated())
                (pending ??= []).Add(generator);
        if (pending is not null)
            foreach (var generator in pending)
                generator.CreateType();

        Dictionary<TypeBuilder, TypeGenerator>? owners = null;
        List<TypeGenerator>? remaining = null;
        foreach (var generator in _generators.Values)
        {
            foreach (var method in generator.MethodGenerators)
            {
                if (method.MethodBase?.DeclaringType is not TypeBuilder builder || builder.IsCreated())
                    continue;

                owners ??= IndexOwners();
                if (owners.Remove(builder, out var match))
                    (remaining ??= []).Add(match);
            }
        }
        if (remaining is not null)
            foreach (var generator in remaining)
                generator.CreateType();
    }

    private Dictionary<TypeBuilder, TypeGenerator> IndexOwners()
    {
        var index = new Dictionary<TypeBuilder, TypeGenerator>(ReferenceEqualityComparer.Instance);
        foreach (var owner in _generators.Values)
            if (owner.TypeBuilder is { } key)
                index.TryAdd(key, owner);
        return index;
    }
}
