using System;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class CollectionLiteralEmission
{
    internal static void Emit(ExpressionGenerator host, BoundCollectionExpression node)
    {
        var target = node.Type!.GetNonNullableType();
        if (SpanElement(target) is { } element)
        {
            var array = host.Compilation.CreateArrayTypeSymbol(element);
            ArrayLiteralEmission.Emit(host, element, node.Elements);
            var conversion = host.Compilation.ClassifyConversion(array, target);
            if (!conversion.Exists || !conversion.IsImplicit)
                throw new InvalidOperationException($"Missing implicit array-to-span conversion from '{array}' to '{target}'.");

            host.EmitConversion(array, target, conversion);
            return;
        }

        if (target is ArrayTypeSymbol arrayType)
        {
            if (!arrayType.IsSZArray)
                throw new NotSupportedException("Collection expressions do not support multidimensional array emission.");

            ArrayLiteralEmission.Emit(host, arrayType.ElementType, node.Elements);
        }
        else if (target is NamedTypeSymbol named)
        {
            Named(host, named, node);
        }
    }

    internal static void Empty(ExpressionGenerator host, BoundEmptyCollectionExpression node)
    {
        if (node.Type is not { } target)
            return;

        if (SpanElement(target) is not null)
            host.EmitDefaultValue(target);
        else if (target is ArrayTypeSymbol array)
            EmptyArray(host, array.ElementType);
        else if (target is NamedTypeSymbol named)
            Named(host, named, null);
    }

    private static TypeSymbol? SpanElement(TypeSymbol type)
        => type is NamedTypeSymbol { Name: "Span" or "ReadOnlySpan", TypeArguments.Length: 1 } named &&
            named.ContainingNamespace?.ToDisplayString() == "System" ? named.TypeArguments[0] : null;

    private static void Named(ExpressionGenerator host, NamedTypeSymbol target, BoundCollectionExpression? node)
    {
        if (target.SpecialType == SpecialType.System_Collections_Generic_IEnumerable_T)
        {
            var element = target.TypeArguments[0];
            if (node is null)
                EmptyArray(host, element);
            else
                ArrayLiteralEmission.Emit(host, element, node.Elements);
            return;
        }

        if (TryImmutableList(host, target, node))
            return;

        if (node is null ? host.TryEmitEmptyCollectionExpressionViaBuilderAttribute(target)
            : host.TryEmitCollectionExpressionViaBuilderAttribute(target, node))
            return;

        if (target.TypeKind == TypeKind.Interface && target.Arity == 1 &&
            host.Compilation.GetTypeByMetadataName("System.Collections.Generic.List`1") is NamedTypeSymbol definition)
        {
            var element = target.TypeArguments[0];
            var list = (NamedTypeSymbol)definition.Construct(element);
            if (host.Compilation.ClassifyConversion(list, target, includeUserDefined: false).Exists)
            {
                if (node is null)
                    Construct(host, list);
                else
                    ArrayLiteralEmission.EmitList(host, list, element, node.Elements);
                return;
            }
        }

        Construct(host, target);
        if (node?.CollectionSymbol is not MethodSymbol add)
            return;

        var il = host.ILGenerator;
        var local = il.DeclareLocal(host.ResolveClrType(target));
        il.Emit(OpCodes.Stloc, local);
        var insertion = CollectionInsertion.Create(host, local, target, add);
        foreach (var item in node.Elements)
            insertion.Emit(item);

        il.Emit(OpCodes.Ldloc, local);
    }

    internal static void Construct(ExpressionGenerator host, NamedTypeSymbol type)
    {
        var ctor = type.Constructors.FirstOrDefault(c => !c.IsStatic && c.Parameters.IsEmpty)
            ?? throw new NotSupportedException("Collection type requires a parameterless constructor");
        if (ctor.OriginalDefinition?.UnderlyingSymbol is SynthesizedDefaultValueTypeConstructorSymbol)
            host.EmitDefaultValue(type);
        else
            host.ILGenerator.Emit(OpCodes.Newobj, host.GetConstructorInfo(ctor));
    }

    private static bool TryImmutableList(ExpressionGenerator host, NamedTypeSymbol target, BoundCollectionExpression? node)
    {
        const string helper = "System.Collections.Immutable.ImmutableList";
        if (target.OriginalDefinition?.ToFullyQualifiedMetadataName() != helper + "`1")
            return false;

        var factory = node is null
            ? host.Compilation.GetTypeByMetadataName(helper)?.GetMembers("Create").OfType<MethodSymbol>()
                .FirstOrDefault(m => m.IsStatic && m.TypeParameters.Length == 1 && m.Parameters.IsEmpty)
            : SequenceConversionEmission.FindCreateRange(host.Compilation, helper);
        if (factory is null)
            return false;

        var element = target.TypeArguments[0];
        if (node is not null)
            ArrayLiteralEmission.Emit(host, element, node.Elements);
        host.ILGenerator.Emit(OpCodes.Call, host.GetMethodInfo(factory.Construct(element)));
        return true;
    }

    private static void EmptyArray(ExpressionGenerator host, TypeSymbol element)
    {
        var factory = host.Compilation.GetTypeByMetadataName("System.Array")?
            .GetMembers("Empty").OfType<MethodSymbol>().FirstOrDefault(method =>
                method.IsStatic && method.DeclaredAccessibility == Accessibility.Public &&
                method.TypeParameters.Length == 1 && method.Parameters.IsEmpty &&
                method.TypeParameters[0].ConstraintKind == TypeParameterConstraintKind.None &&
                method.TypeParameters[0].ConstraintTypes.IsEmpty &&
                method.ReturnType is ArrayTypeSymbol { IsSZArray: true } array &&
                SymbolEqualityComparer.Default.Equals(array.ElementType, method.TypeParameters[0]));
        if (factory is not null)
        {
            host.ILGenerator.Emit(OpCodes.Call, host.GetMethodInfo(factory.Construct(element)));
            return;
        }

        host.ILGenerator.Emit(OpCodes.Ldc_I4_0);
        host.ILGenerator.Emit(OpCodes.Newarr, host.ResolveClrType(element));
    }
}

internal readonly struct CollectionInsertion(ExpressionGenerator host, IILocal local, NamedTypeSymbol target,
    TypeSymbol element, MethodInfo add, OpCode opcode, TypeSymbol? result)
{
    internal static CollectionInsertion Create(ExpressionGenerator host, IILocal local, NamedTypeSymbol target, MethodSymbol add)
    {
        var opcode = !target.IsValueType && (add.IsVirtual || add.ContainingType?.TypeKind == TypeKind.Interface)
            ? OpCodes.Callvirt : OpCodes.Call;
        return new CollectionInsertion(host, local, target, add.Parameters[^1].Type,
            host.GetMethodInfo(add), opcode, add.ReturnType);
    }

    internal void Emit(BoundExpression item)
    {
        if (item is BoundSpreadElement spread)
        {
            Spread(spread);
            return;
        }

        EmitEntry(null, null, null, item);
    }

    internal void EmitEntry(Scope? scope, BoundExpression? key, TypeSymbol? keyType, BoundExpression value)
    {
        // An enumerator's finally must run with no receiver or earlier key on the stack.
        if (CollectionEvaluation.MayEnumerate(value) || (key is not null && CollectionEvaluation.MayEnumerate(key)))
        {
            IILocal? savedKey = null;
            if (key is not null)
            {
                EmitValue(scope, key, keyType!);
                savedKey = AssignmentEmission.Save(host, host.ResolveClrType(keyType!));
            }
            EmitValue(scope, value, element);
            var savedValue = AssignmentEmission.Save(host, host.ResolveClrType(element));
            Receiver();
            if (savedKey is not null)
                host.ILGenerator.Emit(OpCodes.Ldloc, savedKey);
            host.ILGenerator.Emit(OpCodes.Ldloc, savedValue);
        }
        else
        {
            Receiver();
            if (key is not null)
                EmitValue(scope, key, keyType!);
            EmitValue(scope, value, element);
        }
        Add();
    }

    private void EmitValue(Scope? scope, BoundExpression value, TypeSymbol destination)
    {
        if (scope is null)
            host.EmitExpression(value);
        else
            new ExpressionGenerator(scope, value, EmitContext.Value).Emit2();
        if (value.Type is { } source && ValueConversionEmission.ShouldBoxForReferenceTarget(source, destination))
            host.ILGenerator.Emit(OpCodes.Box, host.ResolveClrType(source));
    }

    internal void Receiver()
        => host.ILGenerator.Emit(target.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, local);

    internal void Add()
    {
        var il = host.ILGenerator;
        il.Emit(opcode, add);
        if (result is null || result.SpecialType is SpecialType.System_Void or SpecialType.System_Unit)
            return;

        if (!SymbolEqualityComparer.Default.Equals(result, target))
        {
            var conversion = host.Compilation.ClassifyConversion(result, target, includeUserDefined: false);
            if (!conversion.Exists || !conversion.IsReference)
            {
                il.Emit(OpCodes.Pop);
                return;
            }

            host.EmitConversion(result, target, conversion);
        }

        il.Emit(OpCodes.Stloc, local);
    }

    private void Spread(BoundSpreadElement spread)
    {
        var loop = CollectionEnumeration.Begin(host, spread.Expression);
        Receiver();
        loop.Current(element);
        Add();
        loop.End();
    }
}
