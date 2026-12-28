using System;
using System.Linq;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

internal static class DictionaryLiteralEmission
{
    internal static void Emit(ExpressionGenerator host, BoundDictionaryExpression node)
    {
        if (node.Type is not NamedTypeSymbol target)
            throw new NotSupportedException("Dictionary expressions require a named target type.");

        var add = node.CollectionSymbol as MethodSymbol;
        MethodSymbol? factory = null;
        if (target.OriginalDefinition?.ToFullyQualifiedMetadataName() == "System.Collections.Immutable.ImmutableDictionary`2")
        {
            var definition = host.Compilation.GetTypeByMetadataName("System.Collections.Generic.Dictionary`2")
                ?? throw new NotSupportedException("Missing Dictionary<TKey, TValue>.");
            var key = target.TypeArguments[0];
            var value = target.TypeArguments[1];
            var helper = host.Compilation.GetTypeByMetadataName("System.Collections.Immutable.ImmutableDictionary")
                ?? throw new NotSupportedException("Missing ImmutableDictionary factory.");
            var create = helper.GetMembers("CreateRange").OfType<MethodSymbol>()
                .FirstOrDefault(m => m.IsStatic && m.TypeParameters.Length == 2 && m.Parameters.Length == 1)
                ?? throw new NotSupportedException("Missing ImmutableDictionary.CreateRange<TKey, TValue>.");
            factory = create.Construct(key, value);
            target = (NamedTypeSymbol)definition.Construct(key, value);
            add = null;
        }

        add ??= DictionaryExpressionBinding.FindAdd(target)
            ?? throw new NotSupportedException("Dictionary expression target requires an Add(key, value) method.");
        var il = host.ILGenerator;
        CollectionLiteralEmission.Construct(host, target);
        var local = il.DeclareLocal(host.ResolveClrType(target));
        il.Emit(OpCodes.Stloc, local);
        var insertion = CollectionInsertion.Create(host, local, target, add);
        foreach (var item in node.Elements)
        {
            switch (item)
            {
                case DictionaryEntryBinding entry:
                    insertion.Receiver();
                    host.EmitExpression(entry.Key);
                    host.EmitExpression(entry.Value);
                    insertion.Add();
                    break;
                case DictionarySpreadBinding spread:
                    Spread(host, insertion, spread.Expression, add);
                    break;
                case DictionaryComprehensionBinding comprehension:
                    ComprehensionEmission.EmitDictionary(host, insertion, comprehension);
                    break;
            }
        }

        il.Emit(OpCodes.Ldloc, local);
        if (factory is not null)
            il.Emit(OpCodes.Call, host.GetMethodInfo(factory));
    }

    private static void Spread(ExpressionGenerator host, CollectionInsertion insertion, BoundExpression source, MethodSymbol add)
    {
        var pair = DictionaryElementInference.Spread(source.Type)?.Type
            ?? throw new NotSupportedException("Dictionary spread expressions require IEnumerable<KeyValuePair<TKey, TValue>>.");
        var il = host.ILGenerator;
        var current = il.DeclareLocal(host.ResolveClrType(pair));
        var loop = CollectionEnumeration.Begin(host, source);
        loop.Current(pair);
        il.Emit(OpCodes.Stloc, current);
        insertion.Receiver();
        Read(host, pair, current, "Key", add.Parameters[0].Type);
        Read(host, pair, current, "Value", add.Parameters[1].Type);
        insertion.Add();
        loop.End();
    }

    private static void Read(ExpressionGenerator host, NamedTypeSymbol pair, IILocal current, string name, TypeSymbol target)
    {
        var getter = pair.GetMembers(name).OfType<PropertySymbol>().First().GetMethod
            ?? throw new NotSupportedException($"Missing KeyValuePair.{name} getter.");
        host.ILGenerator.Emit(OpCodes.Ldloca, current);
        host.ILGenerator.Emit(OpCodes.Call, host.GetMethodInfo(getter));
        var source = getter.ReturnType;
        if (!SymbolEqualityComparer.Default.Equals(source, target))
            host.EmitConversion(source, target, host.Compilation.ClassifyConversion(source, target));
    }
}
