using System;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class UnionConversionEmission
{
    internal static bool TryEmit(Generator host, TypeSymbol source, TypeSymbol target,
        Type sourceClr, Type targetClr, Conversion conversion)
    {
        if (conversion.IsImplicit && source is NamedTypeSymbol from && target is NamedTypeSymbol to &&
            UnionFacts.IsStandardCarrierWidening(from, to))
        {
            EmitWidening(host, from, to, sourceClr);
            return true;
        }

        if (!conversion.IsImplicit && source is NamedTypeSymbol owner && owner.TryGetUnion() is not null &&
            TryExtract(host, owner, sourceClr, targetClr, target))
            return true;

        var il = host.ILGenerator;
        if (conversion.MethodSymbol is { } factory)
        {
            var parameter = factory.Parameters[0];
            var argumentType = parameter.GetByRefElementType();
            PrepareArgument(host, source, argumentType);
            if (parameter.RefKind == RefKind.In)
            {
                var argument = il.DeclareLocal(host.ResolveClrType(argumentType));
                il.Emit(OpCodes.Stloc, argument);
                il.Emit(OpCodes.Ldloca, argument);
            }
            if (factory.IsAbstract)
                il.Emit(OpCodes.Constrained, targetClr);
            il.Emit(OpCodes.Call, host.GetMethodInfo(factory));
            return true;
        }

        // Preserve the overload selected by binding, including closed generic arguments.
        if (conversion.ConstructorSymbol is { } constructor)
        {
            PrepareArgument(host, source, constructor.Parameters[0].Type);
            il.Emit(OpCodes.Newobj, host.GetConstructorInfo(constructor));
            return true;
        }

        // Some synthesized conversions carry only the runtime types.
        if (FindConstructor(targetClr, sourceClr) is not { } runtime)
            return false;
        il.Emit(OpCodes.Newobj, runtime);
        return true;
    }

    private static ConstructorInfo? FindConstructor(Type owner, Type source)
    {
        try
        {
            const BindingFlags flags = BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic;
            return owner.GetConstructor(flags, null, [source], null);
        }
        catch (NotSupportedException)
        {
            return null;
        }
    }

    private static void PrepareArgument(Generator host, TypeSymbol source, TypeSymbol parameter)
    {
        if (source.TypeKind == TypeKind.Null && parameter is NullableTypeSymbol nullable &&
            nullable.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            host.ILGenerator.Emit(OpCodes.Pop);
            host.EmitDefaultValue(parameter);
            return;
        }

        if (SymbolEqualityComparer.Default.Equals(source, parameter))
            return;

        var conversion = host.Compilation.ClassifyConversion(source, parameter, includeUserDefined: false);
        if (conversion.Exists && !conversion.IsIdentity)
            host.EmitConversion(source, parameter, conversion);
    }

    private static void EmitWidening(Generator host, NamedTypeSymbol source, NamedTypeSymbol target, Type sourceClr)
    {
        var il = host.ILGenerator;
        var input = il.DeclareLocal(sourceClr);
        var done = il.DefineLabel();
        il.Emit(OpCodes.Stloc, input);
        var provider = UnionFacts.GetMemberProvider(source);
        var parts = source.TypeArguments;
        for (var i = 0; i < parts.Length; i++)
        {
            // Standard carriers have at most five alternatives.
            var part = parts[i];
            if (parts.IndexOf(part, 0, i, SymbolEqualityComparer.Default) >= 0)
                continue;

            var extractor = DiscriminatedUnionConversion.FindExtractor(provider ?? source, part)
                ?? throw new InvalidOperationException("Missing standard union extractor.");
            var payload = il.DeclareLocal(host.ResolveClrType(part));
            var next = il.DefineLabel();
            EmitProbe(host, sourceClr, input, payload, extractor, provider is not null);
            il.Emit(OpCodes.Brfalse, next);
            il.Emit(OpCodes.Ldloc, payload);
            host.EmitConversion(part, target, host.Compilation.ClassifyConversion(part, target));
            il.Emit(OpCodes.Br, done);
            il.MarkLabel(next);
        }

        // An inactive default stays inactive when widened.
        host.EmitDefaultValue(target);
        il.MarkLabel(done);
    }

    private static bool TryExtract(Generator host, NamedTypeSymbol owner, Type sourceClr, Type targetClr, TypeSymbol member)
    {
        var provider = UnionFacts.GetMemberProvider(owner);
        var extractor = DiscriminatedUnionConversion.FindExtractor(provider ?? owner, member);
        if (extractor is null)
            return false;

        var il = host.ILGenerator;
        var input = il.DeclareLocal(sourceClr);
        var payload = il.DeclareLocal(targetClr);
        var success = il.DefineLabel();
        il.Emit(OpCodes.Stloc, input);
        EmitProbe(host, sourceClr, input, payload, extractor, provider is not null);
        il.Emit(OpCodes.Brtrue, success);
        EmitFailure(il);
        il.MarkLabel(success);
        il.Emit(OpCodes.Ldloc, payload);
        return true;
    }

    private static void EmitProbe(Generator host, Type owner, IILocal input, IILocal payload, MethodSymbol extractor, bool viaProvider)
    {
        var il = host.ILGenerator;
        il.Emit(owner.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, input);
        il.Emit(OpCodes.Ldloca, payload);
        if (viaProvider && owner.IsValueType)
            il.Emit(OpCodes.Constrained, owner);
        il.Emit(viaProvider ? OpCodes.Callvirt : OpCodes.Call, host.GetMethodInfo(extractor));
    }

    internal static bool TryEmitObject(Generator host, NamedTypeSymbol target, Type targetClr, UnionSymbol union)
    {
        var variants = union.Variants;
        // Leave the stack untouched when ordinary unboxing must handle the conversion.
        for (var i = 0; i < variants.Length; i++)
        {
            var conversion = host.Compilation.ClassifyConversion(variants[i], target);
            if (!conversion.Exists || !conversion.IsImplicit)
                continue;

            EmitObject(host, target, targetClr, variants, i, conversion);
            return true;
        }

        return false;
    }

    private static void EmitObject(Generator host, NamedTypeSymbol target, Type targetClr,
        ImmutableArray<TypeSymbol> variants, int first, Conversion firstConversion)
    {
        var il = host.ILGenerator;
        var boxed = il.DeclareLocal(typeof(object));
        var actual = il.DeclareLocal(typeof(Type));
        var done = il.DefineLabel();
        var failed = il.DefineLabel();
        il.Emit(OpCodes.Stloc, boxed);
        il.Emit(OpCodes.Ldloc, boxed);
        il.Emit(OpCodes.Brfalse, failed);
        il.Emit(OpCodes.Ldloc, boxed);
        il.Emit(OpCodes.Callvirt, RuntimeMethods.ObjectType);
        il.Emit(OpCodes.Stloc, actual);

        var checkVariants = EmitExactLoad(il, boxed, actual, targetClr);
        il.Emit(OpCodes.Br, done);
        il.MarkLabel(checkVariants);

        for (var i = first; i < variants.Length; i++)
        {
            var variant = variants[i];
            var conversion = i == first ? firstConversion : host.Compilation.ClassifyConversion(variant, target);
            if (!conversion.Exists || !conversion.IsImplicit)
                continue;

            var next = EmitExactLoad(il, boxed, actual, host.ResolveClrType(variant));
            host.EmitConversion(variant, target, conversion);
            il.Emit(OpCodes.Br, done);
            il.MarkLabel(next);
        }

        il.MarkLabel(failed);
        EmitFailure(il);
        il.MarkLabel(done);
    }

    private static ILLabel EmitExactLoad(IILBuilder il, IILocal boxed, IILocal actual, Type expected)
    {
        var next = il.DefineLabel();
        il.Emit(OpCodes.Ldloc, actual);
        il.Emit(OpCodes.Ldtoken, expected);
        il.Emit(OpCodes.Call, RuntimeMethods.FromHandle);
        il.Emit(OpCodes.Call, RuntimeMethods.Equality);
        il.Emit(OpCodes.Brfalse, next);
        il.Emit(OpCodes.Ldloc, boxed);
        il.Emit(expected.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, expected);
        return next;
    }

    private static void EmitFailure(IILBuilder il)
    {
        il.Emit(OpCodes.Newobj, RuntimeMethods.InvalidCast);
        il.Emit(OpCodes.Throw);
    }

    private static class RuntimeMethods
    {
        internal static readonly ConstructorInfo InvalidCast = typeof(InvalidCastException).GetConstructor(Type.EmptyTypes)!;
        internal static readonly MethodInfo ObjectType = typeof(object).GetMethod(nameof(object.GetType), Type.EmptyTypes)!;
        internal static readonly MethodInfo FromHandle = typeof(Type).GetMethod(nameof(Type.GetTypeFromHandle), [typeof(RuntimeTypeHandle)])!;
        internal static readonly MethodInfo Equality = typeof(Type).GetMethod("op_Equality", [typeof(Type), typeof(Type)])!;
    }
}
