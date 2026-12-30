using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class EmbeddedCoreTypes
{
    private static Type RuntimeType(CodeGenerator generator, SpecialType type) =>
        TypeSymbolExtensionsForCodeGen.GetClrType(generator.Compilation.GetSpecialType(type), generator);

    internal static Type ResolveUnionInterface(CodeGenerator generator)
    {
        var compilation = generator.Compilation;
        var name = compilation.RuntimeUnionInterfaceTypeName;
        if (compilation.GetTypeByMetadataName(name) is PENamedTypeSymbol symbol)
            return symbol.GetTypeInfo().AsType();

        if (!compilation.Options.EmbedCoreTypes)
            throw new InvalidOperationException($"Type '{name}' not found in runtime assemblies.");

        var objectType = RuntimeType(generator, SpecialType.System_Object);
        var builder = generator.ModuleBuilder.DefineType(
            name,
            TypeAttributes.Public | TypeAttributes.Interface | TypeAttributes.Abstract);
        var value = builder.DefineProperty("Value", PropertyAttributes.None, objectType, null);
        var getter = builder.DefineMethod(
            "get_Value",
            MethodAttributes.Public | MethodAttributes.Abstract | MethodAttributes.Virtual |
                MethodAttributes.HideBySig | MethodAttributes.SpecialName | MethodAttributes.NewSlot,
            objectType,
            Type.EmptyTypes);
        value.SetGetMethod(getter);
        return builder.CreateType() ?? throw new InvalidOperationException("Could not create the union interface.");
    }

    internal static Type ResolveUnit(CodeGenerator generator)
    {
        var compilation = generator.Compilation;
        if (!compilation.Options.EmbedCoreTypes && compilation.DotNetHostRuntime.ResolveRuntimeType("System.Unit") is { } unit)
            return unit;

        var builder = generator.ModuleBuilder.DefineType(
            "System.Unit",
            TypeAttributes.Public | TypeAttributes.Sealed | TypeAttributes.SequentialLayout,
            RuntimeType(generator, SpecialType.System_ValueType));
        builder.DefineField("Value", builder, FieldAttributes.Public | FieldAttributes.Static | FieldAttributes.InitOnly);

        const MethodAttributes methods = MethodAttributes.Public | MethodAttributes.HideBySig | MethodAttributes.Virtual;
        const MethodAttributes equals = methods | MethodAttributes.Final;
        var boolean = RuntimeType(generator, SpecialType.System_Boolean);
        var typedEquals = builder.DefineMethod("Equals", equals, boolean, [builder]).GetILGenerator();
        typedEquals.Emit(OpCodes.Ldc_I4_1);
        typedEquals.Emit(OpCodes.Ret);

        var objectEquals = builder.DefineMethod("Equals", equals, boolean, [RuntimeType(generator, SpecialType.System_Object)]).GetILGenerator();
        objectEquals.Emit(OpCodes.Ldarg_1);
        objectEquals.Emit(OpCodes.Isinst, builder);
        objectEquals.Emit(OpCodes.Ldnull);
        objectEquals.Emit(OpCodes.Cgt_Un);
        objectEquals.Emit(OpCodes.Ret);

        var hash = builder.DefineMethod("GetHashCode", methods, RuntimeType(generator, SpecialType.System_Int32), Type.EmptyTypes).GetILGenerator();
        hash.Emit(OpCodes.Ldc_I4_0);
        hash.Emit(OpCodes.Ret);

        var text = builder.DefineMethod("ToString", methods, RuntimeType(generator, SpecialType.System_String), Type.EmptyTypes).GetILGenerator();
        text.Emit(OpCodes.Ldstr, "()");
        text.Emit(OpCodes.Ret);
        return builder.CreateType() ?? throw new InvalidOperationException("Could not create System.Unit.");
    }
}
