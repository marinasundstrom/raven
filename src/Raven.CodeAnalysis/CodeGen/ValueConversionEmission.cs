using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class ValueConversionEmission
{
    private static bool MayRequireBoxing(TypeSymbol type)
        => type.IsValueType || type is TypeParameterSymbol parameter &&
            (parameter.ConstraintKind & TypeParameterConstraintKind.ReferenceType) == 0;

    internal static bool ShouldBoxForReferenceTarget(TypeSymbol source, TypeSymbol target)
        => MayRequireBoxing(source) && !MayRequireBoxing(target);

    internal static bool RequiresNullableProjectionConversion(TypeSymbol source, TypeSymbol target)
        => source is NullableTypeSymbol from && target is NullableTypeSymbol to &&
           from.GetNullableAbiProjection() != to.GetNullableAbiProjection() &&
           SymbolEqualityComparer.Default.Equals(from.UnderlyingType, to.UnderlyingType);

    // Nullable<T> cannot be queried directly while T is still being emitted.
    private static bool NeedsProjection(Type owner)
        => owner is TypeBuilder || owner.GetType().FullName == "System.Reflection.Emit.TypeBuilderInstantiation";

    private static MethodInfo GetMethod(Type owner, string name)
    {
        var project = NeedsProjection(owner);
        var lookup = project ? owner.GetGenericTypeDefinition() : owner;
        var method = lookup.GetMethod(name, Type.EmptyTypes)
            ?? throw new MissingMethodException(lookup.FullName, name);
        return project ? TypeBuilder.GetMethod(owner, method) : method;
    }

    internal static MethodInfo GetNullableHasValueGetter(Type owner) => GetMethod(owner, "get_HasValue");

    internal static MethodInfo GetNullableValueGetter(Type owner) => GetMethod(owner, "get_Value");

    internal static MethodInfo GetNullableGetValueOrDefault(Type owner) => GetMethod(owner, "GetValueOrDefault");

    internal static ConstructorInfo GetNullableConstructor(Type owner, Type underlying)
    {
        var project = NeedsProjection(owner);
        var lookup = project ? owner.GetGenericTypeDefinition() : owner;
        var argument = project ? lookup.GetGenericArguments()[0] : underlying;
        var constructor = lookup.GetConstructor([argument])
            ?? throw new MissingMethodException(lookup.FullName, ".ctor");
        return project ? TypeBuilder.GetConstructor(owner, constructor) : constructor;
    }

    internal static void EmitNullable(Generator host, TypeSymbol source, NullableTypeSymbol target,
        Type sourceClr, Type targetClr, Conversion conversion)
    {
        var il = host.ILGenerator;
        if (conversion.IsUnboxing && !sourceClr.IsValueType)
        {
            // Unbox the nullable itself so a null reference yields an empty value.
            il.Emit(OpCodes.Unbox_Any, targetClr);
            return;
        }

        if (source is NullableTypeSymbol nullable)
        {
            var projection = nullable.GetNullableAbiProjection();
            if (conversion.IsLifted && projection == NullableAbiProjection.NullableValueType)
            {
                EmitLifted(host, nullable.UnderlyingType, target.UnderlyingType, sourceClr, targetClr);
                return;
            }

            if (!SymbolEqualityComparer.Default.Equals(nullable.UnderlyingType, target.UnderlyingType))
                throw new NotSupportedException("Unsupported nullable conversion");
            if (projection == target.GetNullableAbiProjection())
                return;
            source = nullable.UnderlyingType;
        }

        EmitPresent(host, source, target.UnderlyingType, targetClr);
    }

    private static void EmitLifted(Generator host, TypeSymbol source, TypeSymbol target, Type sourceClr, Type targetClr)
    {
        var il = host.ILGenerator;
        var input = il.DeclareLocal(sourceClr);
        var empty = il.DeclareLocal(targetClr);
        var present = il.DefineLabel();
        var done = il.DefineLabel();

        il.Emit(OpCodes.Stloc, input);
        il.Emit(OpCodes.Ldloca, input);
        il.Emit(OpCodes.Call, GetNullableHasValueGetter(sourceClr));
        il.Emit(OpCodes.Brtrue, present);
        il.Emit(OpCodes.Ldloca, empty);
        il.Emit(OpCodes.Initobj, targetClr);
        il.Emit(OpCodes.Ldloc, empty);
        il.Emit(OpCodes.Br, done);

        il.MarkLabel(present);
        il.Emit(OpCodes.Ldloca, input);
        il.Emit(OpCodes.Call, GetNullableGetValueOrDefault(sourceClr));
        EmitPresent(host, source, target, targetClr);
        il.MarkLabel(done);
    }

    private static void EmitPresent(Generator host, TypeSymbol source, TypeSymbol target, Type targetClr)
    {
        if (!SymbolEqualityComparer.Default.Equals(source, target))
            host.EmitConversion(source, target, host.Compilation.ClassifyConversion(source, target));

        host.ILGenerator.Emit(OpCodes.Newobj, GetNullableConstructor(targetClr, host.ResolveClrType(target)));
    }
}
