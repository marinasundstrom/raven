using System;
using System.Reflection;
using System.Reflection.Emit;

namespace Raven.CodeAnalysis.CodeGen;

// Keep constructor builders. Looking up constructors on a completed type requires
// parameter metadata that is unavailable on browser WebAssembly.
internal readonly record struct EmbeddedAttribute(Type RuntimeType, ConstructorInfo Constructor, ConstructorInfo? ArrayConstructor = null);

internal static class EmbeddedAttributes
{
    private static readonly ConstructorInfo UsageConstructor = typeof(AttributeUsageAttribute).GetConstructor([typeof(AttributeTargets)])
        ?? throw new InvalidOperationException("Missing AttributeUsageAttribute(AttributeTargets) constructor.");

    private static readonly PropertyInfo Inherited = typeof(AttributeUsageAttribute).GetProperty(nameof(AttributeUsageAttribute.Inherited))!;
    private static readonly PropertyInfo AllowMultiple = typeof(AttributeUsageAttribute).GetProperty(nameof(AttributeUsageAttribute.AllowMultiple))!;

    internal static EmbeddedAttribute Nullable(ModuleBuilder module)
    {
        var builder = module.DefineType("System.Runtime.CompilerServices.NullableAttribute", TypeAttributes.NotPublic | TypeAttributes.Sealed, typeof(Attribute));
        var flags = builder.DefineField("NullableFlags", typeof(byte[]), FieldAttributes.Public | FieldAttributes.InitOnly);
        var single = builder.DefineConstructor(MethodAttributes.Public, CallingConventions.Standard, [typeof(byte)]);
        var baseConstructor = BaseConstructor(typeof(Attribute));
        var il = single.GetILGenerator();
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Call, baseConstructor);
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Ldc_I4_1);
        il.Emit(OpCodes.Newarr, typeof(byte));
        il.Emit(OpCodes.Dup);
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Ldarg_1);
        il.Emit(OpCodes.Stelem_I1);
        il.Emit(OpCodes.Stfld, flags);
        il.Emit(OpCodes.Ret);

        var array = DefineConstructor(builder, baseConstructor, [typeof(byte[])], [flags]);
        return new EmbeddedAttribute(builder.CreateType()!, single, array);
    }

    internal static EmbeddedAttribute NullableContext(ModuleBuilder module)
    {
        var builder = module.DefineType("System.Runtime.CompilerServices.NullableContextAttribute", TypeAttributes.NotPublic | TypeAttributes.Sealed, typeof(Attribute));
        SetUsage(builder, AttributeTargets.Class | AttributeTargets.Struct | AttributeTargets.Method | AttributeTargets.Interface | AttributeTargets.Delegate, false, false);
        var flag = builder.DefineField("Flag", typeof(byte), FieldAttributes.Public | FieldAttributes.InitOnly);
        var constructor = DefineConstructor(builder, BaseConstructor(typeof(Attribute)), [typeof(byte)], [flag]);
        return new EmbeddedAttribute(builder.CreateType()!, constructor);
    }

    internal static EmbeddedAttribute Union(CodeGenerator generator)
        => Define(generator.ModuleBuilder, "System.Runtime.CompilerServices.UnionAttribute", AttributeBase(generator),
            Type.EmptyTypes, []);

    internal static EmbeddedAttribute UnionCase(CodeGenerator generator)
    {
        var text = RuntimeType(generator, SpecialType.System_String);
        return Define(generator.ModuleBuilder, "Raven.Runtime.CompilerServices.RavenUnionCaseAttribute", AttributeBase(generator),
            [text, text, RuntimeType(generator, SpecialType.System_Int32)], ["CaseTypeMetadataName", "Name", "Ordinal"],
            AttributeTargets.Class | AttributeTargets.Struct, false, true);
    }

    internal static EmbeddedAttribute UnionCompanion(CodeGenerator generator)
        => Define(generator.ModuleBuilder, "Raven.Runtime.CompilerServices.RavenUnionCompanionAttribute", AttributeBase(generator),
            [RuntimeType(generator, SpecialType.System_String)], ["UnionTypeMetadataName"], AttributeTargets.Class, false);

    internal static EmbeddedAttribute OptionNone(CodeGenerator generator, string metadataName)
        => Define(generator.ModuleBuilder, metadataName, AttributeBase(generator), Type.EmptyTypes, [], AttributeTargets.Parameter, false);

    internal static EmbeddedAttribute Pattern(CodeGenerator generator)
        => Define(generator.ModuleBuilder, ParameterPatternFacts.AttributeMetadataName, AttributeBase(generator),
            [typeof(int), typeof(string)], ["Version", "Pattern"], AttributeTargets.Parameter);

    internal static EmbeddedAttribute ClosedHierarchy(CodeGenerator generator)
        => Define(generator.ModuleBuilder, "System.Runtime.CompilerServices.ClosedHierarchyAttribute", AttributeBase(generator),
            [RuntimeType(generator, SpecialType.System_Type).MakeArrayType()], ["PermittedTypes"],
            visibility: TypeAttributes.NotPublic);

    internal static EmbeddedAttribute ExtensionMarker(ModuleBuilder module)
        => Define(module, "System.Runtime.CompilerServices.ExtensionMarkerAttribute", typeof(Attribute),
            [typeof(string)], ["Name"], AttributeTargets.Class | AttributeTargets.Struct | AttributeTargets.Enum |
            AttributeTargets.Method | AttributeTargets.Property | AttributeTargets.Field | AttributeTargets.Event |
            AttributeTargets.Interface | AttributeTargets.Delegate);

    internal static EmbeddedAttribute FixedLength(ModuleBuilder module)
        => Define(module, "System.Runtime.CompilerServices.FixedLengthArrayAttribute", typeof(Attribute),
            [typeof(int)], ["Length"], AttributeTargets.Field | AttributeTargets.Property | AttributeTargets.Parameter | AttributeTargets.ReturnValue);

    private static Type AttributeBase(CodeGenerator generator)
        => TypeSymbolExtensionsForCodeGen.GetClrType(generator.Compilation.GetTypeByMetadataName("System.Attribute")
            ?? throw new InvalidOperationException("Missing System.Attribute."), generator);

    private static Type RuntimeType(CodeGenerator generator, SpecialType type)
        => TypeSymbolExtensionsForCodeGen.GetClrType(generator.Compilation.GetSpecialType(type), generator);

    private static ConstructorInfo BaseConstructor(Type parent)
        => parent.GetConstructor(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic, null, Type.EmptyTypes, null)
            ?? throw new InvalidOperationException("Missing Attribute base constructor.");

    private static EmbeddedAttribute Define(ModuleBuilder module, string name, Type parent, Type[] types, string[] properties,
        AttributeTargets targets = 0, bool inherited = true, bool multiple = false,
        TypeAttributes visibility = TypeAttributes.Public)
    {
        var builder = module.DefineType(name, visibility | TypeAttributes.Sealed, parent);
        if (targets != 0)
            SetUsage(builder, targets, inherited, multiple);

        var fields = new FieldBuilder[types.Length];
        for (var i = 0; i < types.Length; i++)
            fields[i] = DefineProperty(builder, properties[i], types[i]);

        var constructor = DefineConstructor(builder, BaseConstructor(parent), types, fields);
        return new EmbeddedAttribute(builder.CreateType()!, constructor);
    }

    private static void SetUsage(TypeBuilder builder, AttributeTargets targets, bool inherited, bool multiple)
    {
        var usage = multiple
            ? new CustomAttributeBuilder(UsageConstructor, [targets], [AllowMultiple, Inherited], [true, inherited])
            : inherited
                ? new CustomAttributeBuilder(UsageConstructor, [targets])
                : new CustomAttributeBuilder(UsageConstructor, [targets], [Inherited], [false]);
        builder.SetCustomAttribute(usage);
    }

    private static FieldBuilder DefineProperty(TypeBuilder builder, string name, Type type)
    {
        var fieldName = name == "PermittedTypes" ? "_permittedTypes" : $"<{name}>k__BackingField";
        var field = builder.DefineField(fieldName, type, FieldAttributes.Private | FieldAttributes.InitOnly);
        var property = builder.DefineProperty(name, PropertyAttributes.None, type, null);
        var getter = builder.DefineMethod("get_" + name, MethodAttributes.Public | MethodAttributes.HideBySig | MethodAttributes.SpecialName,
            type, Type.EmptyTypes);
        var il = getter.GetILGenerator();
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Ldfld, field);
        il.Emit(OpCodes.Ret);
        property.SetGetMethod(getter);
        return field;
    }

    private static ConstructorBuilder DefineConstructor(TypeBuilder builder, ConstructorInfo parent, Type[] types, FieldBuilder[] fields)
    {
        var constructor = builder.DefineConstructor(MethodAttributes.Public, CallingConventions.Standard, types);
        var il = constructor.GetILGenerator();
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Call, parent);
        for (var i = 0; i < fields.Length; i++)
        {
            il.Emit(OpCodes.Ldarg_0);
            il.Emit(OpCodes.Ldarg, (short)(i + 1));
            il.Emit(OpCodes.Stfld, fields[i]);
        }

        il.Emit(OpCodes.Ret);
        return constructor;
    }
}
