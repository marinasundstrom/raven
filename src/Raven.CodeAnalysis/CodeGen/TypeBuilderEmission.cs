using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis.CodeGen;

internal sealed class TypeBuilderEmission(CodeGenerator host, Dictionary<TypeSymbol, TypeGenerator> generators)
{
    internal static TypeSymbol Definition(TypeSymbol type)
        => type is NamedTypeSymbol { IsGenericType: true, ConstructedFrom: NamedTypeSymbol definition }
            ? definition : type;

    internal TypeGenerator GetOrCreate(TypeSymbol type)
    {
        var definition = Definition(type);
        if (!generators.TryGetValue(definition, out var generator))
        {
            generator = new TypeGenerator(host, definition);
            generators.Add(definition, generator);
        }
        return generator;
    }

    internal void DefineTypes()
    {
        PrintDebug("Defining type builders...");
        var compilation = host.Compilation;
        var roots = new List<TypeSymbol>();
        foreach (var type in compilation.Module.GlobalNamespace.GetAllTypesRecursive())
            if (type.DeclaringSyntaxReferences.Length > 0)
                roots.Add(type);

        var declaredCount = roots.Count;
        foreach (var tree in compilation.SyntaxTrees)
        {
            var model = compilation.GetSemanticModel(tree);
            foreach (var node in tree.GetRoot().DescendantNodes())
                if (node is ExtensionDeclarationSyntax extension && model.GetDeclaredSymbol(extension) is TypeSymbol type &&
                    type.DeclaringSyntaxReferences.Length > 0)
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
        if (!seen.Add(definition) || !generators.TryGetValue(definition, out var generator))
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
        foreach (var generator in generators.Values.ToArray())
            generator.ApplyDeferredTypeBuilderAttributes();
    }

    internal void DefineMemberBuilders()
    {
        PrintDebug("Defining member builders for all types.");
        var owners = generators.Values.ToArray();
        // A derived interface can require a slot on a non-virtual base member.
        foreach (var owner in owners)
            owner.PrepareInheritedInterfaceSlots();
        foreach (var owner in owners)
            owner.DefineMemberBuilders();

        PrintDebug("Completing interface implementations for all types.");
        foreach (var owner in generators.Values.ToArray())
            owner.CompleteInterfaceImplementations();
    }

    internal void EmitMemberILBodies()
    {
        PrintDebug("Emitting IL bodies for members.");
        foreach (var generator in generators.Values.ToArray())
            generator.EmitMemberILBodies();
    }

    internal void CreateTypes()
    {
        PrintDebug("Creating runtime types.");
        foreach (var generator in generators.Values.OrderBy(static owner => Depth(owner.TypeSymbol)))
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
        foreach (var generator in generators.Values)
            if (generator.TypeBuilder is { } builder && !builder.IsCreated())
                (pending ??= []).Add(generator);
        if (pending is not null)
            foreach (var generator in pending)
                generator.CreateType();

        Dictionary<TypeBuilder, TypeGenerator>? owners = null;
        List<TypeGenerator>? remaining = null;
        foreach (var generator in generators.Values)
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
        foreach (var owner in generators.Values)
            if (owner.TypeBuilder is { } key)
                index.TryAdd(key, owner);
        return index;
    }
}
