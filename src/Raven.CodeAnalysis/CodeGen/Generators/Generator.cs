using System;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.ValueConversionEmission;

namespace Raven.CodeAnalysis.CodeGen;

internal abstract class Generator(Generator? parent = null)
{
    public Generator? Parent { get; } = parent;

    public Compilation Compilation => MethodBodyGenerator.Compilation;

    public MethodGenerator MethodGenerator => MethodBodyGenerator.MethodGenerator;

    public virtual MethodBodyGenerator MethodBodyGenerator => Parent!.MethodBodyGenerator;

    public MethodSymbol MethodSymbol => MethodBodyGenerator.MethodSymbol;

    public IILBuilder ILGenerator => MethodBodyGenerator.ILGenerator;

    public virtual void Emit()
    {

    }

    public virtual void AddLocal(LocalSymbol localSymbol, IILocal builder)
    {
        Parent?.AddLocal(localSymbol, builder);
    }

    public virtual IILocal? GetLocal(LocalSymbol localSymbol)
    {
        return Parent?.GetLocal(localSymbol);
    }

    public bool IsInsideExceptionHandler => ExceptionExitLabel is not null;

    public virtual ILLabel? ExceptionExitLabel => Parent?.ExceptionExitLabel;

    internal static Type InstantiateType(Type type)
    {
        if ((type is TypeBuilder && type.ContainsGenericParameters) || type.IsGenericTypeDefinition)
        {
            var parameters = type.GetGenericArguments();
            return parameters.Length == 0 ? type : type.MakeGenericType(parameters);
        }

        return type;
    }

    public Type ResolveClrType(TypeSymbol typeSymbol)
    {
        return MethodBodyGenerator.ResolveClrType(typeSymbol);
    }

    public MemberInfo? GetMemberBuilder(SourceSymbol sourceSymbol) => MethodGenerator.TypeGenerator.CodeGen.GetMemberBuilder(sourceSymbol);

    protected void EmitUnexpectedNeverReturn()
    {
        ILGenerator.Emit(OpCodes.Ldstr, "A computation declared to never return completed normally.");
        ILGenerator.Emit(OpCodes.Newobj, RuntimeMembers.InvalidOperation);
        ILGenerator.Emit(OpCodes.Throw);
    }

    internal void EmitConversion(TypeSymbol from, TypeSymbol to, Conversion conversion, bool isChecked = false)
    {
        // Imported signatures can retain System.Nullable<T> rather than Raven's
        // nullable wrapper. Use the same shape as conversion classification.
        from = NullableConversion.NormalizeExplicitGeneric(from);
        to = NullableConversion.NormalizeExplicitGeneric(to);

        if (conversion.IsIdentity && !RequiresNullableProjectionConversion(from, to))
            return;

        if (from.IsNever())
        {
            EmitUnexpectedNeverReturn();
            return;
        }

        if (to is RefTypeSymbol && from is AddressTypeSymbol)
            return;

        // A direct enum numeric conversion only depends on the enum's metadata
        // underlying type. Resolve it before asking Reflection.Emit for runtime
        // types so target-only enums can be converted without being loadable in
        // the compiler host.
        if (conversion.IsNumeric &&
            (from.TypeKind == TypeKind.Enum || to.TypeKind == TypeKind.Enum))
        {
            NumericConversionEmission.Emit(this, from, to, isChecked);
            return;
        }

        var fromClrType = ResolveClrType(from);
        var toClrType = ResolveClrType(to);

        if (fromClrType == toClrType)
            return;

        if (from.TypeKind == TypeKind.Null &&
            to is NullableTypeSymbol nullableValueType &&
            nullableValueType.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            ILGenerator.Emit(OpCodes.Pop);
            EmitDefaultValue(nullableValueType);
            return;
        }

        if (from.TypeKind == TypeKind.Null && conversion.IsReference)
            return;

        if (conversion.IsUserDefined && !conversion.IsLifted && conversion.MethodSymbol is MethodSymbol userDefinedMethod)
        {
            var parameterType = userDefinedMethod.Parameters[0].Type;
            if (!SymbolEqualityComparer.Default.Equals(from, parameterType))
            {
                var parameterConversion = Compilation.ClassifyConversion(
                    from,
                    parameterType,
                    includeUserDefined: IsReadOnlySpanCastUpMethod(userDefinedMethod));
                if (parameterConversion.Exists && parameterConversion.IsImplicit)
                    EmitConversion(from, parameterType, parameterConversion);
            }

            ILGenerator.Emit(OpCodes.Call, GetMethodInfo(userDefinedMethod));
            return;
        }

        if (to is NullableTypeSymbol nullableReference &&
            nullableReference.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
        {
            EmitConversion(from, nullableReference.UnderlyingType, conversion);
            return;
        }

        if (to is NullableTypeSymbol nullableTo &&
            nullableTo.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            EmitNullable(this, from, nullableTo, fromClrType, toClrType, conversion);
            return;
        }

        if (from.SpecialType == SpecialType.System_Object && (conversion.IsUnboxing || conversion.IsReference) &&
            to is NamedTypeSymbol carrier && carrier.TryGetUnion() is UnionSymbol union &&
            UnionConversionEmission.TryEmitObject(this, carrier, toClrType, union))
            return;

        if (conversion.IsUnion && UnionConversionEmission.TryEmit(this, from, to, fromClrType, toClrType, conversion))
            return;

        if (conversion.IsNumeric)
        {
            NumericConversionEmission.Emit(this, from, to, isChecked);
            return;
        }

        if (conversion.IsUnboxing)
        {
            // Equal runtime types and numeric conversions have already returned.
            ILGenerator.Emit(OpCodes.Unbox_Any, toClrType);
            return;
        }

        if (conversion.IsBoxing)
        {
            // Generic type parameters can require boxing even when reflection does not
            // report IsValueType=true on the parameter type itself.
            if (!fromClrType.IsValueType && !fromClrType.IsGenericParameter)
                return;

            ILGenerator.Emit(OpCodes.Box, fromClrType);
            if (!SymbolEqualityComparer.Default.Equals(from, to) &&
                to.SpecialType != SpecialType.System_Object)
                ILGenerator.Emit(OpCodes.Castclass, toClrType);
            return;
        }

        // A class constraint restricts instantiations, but the CLI stack still holds T.
        // Boxing T exposes the reference without changing the object's identity.
        if (conversion.IsReference &&
            (ShouldBoxForReferenceTarget(from, to) ||
             (fromClrType.IsGenericParameter && !toClrType.IsGenericParameter && to.IsReferenceType)))
        {
            ILGenerator.Emit(OpCodes.Box, fromClrType);
            if (!fromClrType.Equals(toClrType) &&
                to.SpecialType != SpecialType.System_Object)
                ILGenerator.Emit(OpCodes.Castclass, toClrType);
            return;
        }

        if (conversion.IsReference)
        {
            if (conversion.IsImplicit)
                return;

            if (toClrType.IsGenericParameter)
            {
                ILGenerator.Emit(OpCodes.Unbox_Any, toClrType);
                return;
            }

            ILGenerator.Emit(OpCodes.Castclass, toClrType);
            return;
        }

        if (conversion.IsPointer)
        {
            if (from is PointerTypeSymbol && to is not PointerTypeSymbol)
                NumericConversionEmission.Emit(this, Compilation.GetSpecialType(SpecialType.System_UIntPtr), to, isChecked);
            else if (from is not PointerTypeSymbol && to is PointerTypeSymbol && from.SpecialType != SpecialType.None)
                NumericConversionEmission.Emit(this, from, Compilation.GetSpecialType(SpecialType.System_UIntPtr), isChecked);
            else
                ILGenerator.Emit(OpCodes.Conv_U);
            return;
        }

        throw new NotSupportedException("Unsupported conversion");
    }

    private static bool IsReadOnlySpanCastUpMethod(MethodSymbol method)
        => method.Name == "CastUp" &&
           method.IsStatic &&
           method.Arity == 1 &&
           method.ContainingType is
           {
               Name: "ReadOnlySpan",
               ContainingNamespace: { } containingNamespace
           } &&
           containingNamespace.ToDisplayString() == "System";

    internal void EmitDefaultValue(TypeSymbol type)
    {
        if (type is PointerTypeSymbol)
        {
            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            ILGenerator.Emit(OpCodes.Conv_U);
            return;
        }

        if (type.GetNonNullableType() is TypeParameterSymbol || type.IsValueType)
        {
            var il = ILGenerator;
            var clr = ResolveClrType(type);
            var local = il.DeclareLocal(clr);
            il.Emit(OpCodes.Ldloca, local);
            il.Emit(OpCodes.Initobj, clr);
            il.Emit(OpCodes.Ldloc, local);
            return;
        }

        ILGenerator.Emit(OpCodes.Ldnull);
    }

    public MethodInfo GetMethodInfo(MethodSymbol methodSymbol)
    {
        methodSymbol = SubstituteAsyncStateMachineMethodTypeParameters(methodSymbol);
        return MethodGenerator.TypeGenerator.CodeGen.GetMethodInfoOrMetadataProxy(methodSymbol);
    }

    public ConstructorInfo GetConstructorInfo(MethodSymbol constructorSymbol)
    {
        constructorSymbol = SubstituteAsyncStateMachineMethodTypeParameters(constructorSymbol);
        return MethodGenerator.TypeGenerator.CodeGen.GetConstructorInfoOrMetadataProxy(constructorSymbol);
    }

    private MethodSymbol SubstituteAsyncStateMachineMethodTypeParameters(MethodSymbol methodSymbol)
    {
        return MethodGenerator.MethodSymbol.ContainingType switch
        {
            SynthesizedAsyncStateMachineTypeSymbol machine => machine.SubstituteAsyncMethodTypeParameters(methodSymbol),
            ConstructedNamedTypeSymbol { ConstructedFrom: SynthesizedAsyncStateMachineTypeSymbol machine } =>
                machine.SubstituteAsyncMethodTypeParameters(methodSymbol),
            _ => methodSymbol
        };
    }

    protected void EmitRangeLoopIncrement(TypeSymbol elementType, IILocal currentLocal, IILocal stepLocal, ILLabel endLabel)
    {
        var il = ILGenerator;
        var specialType = (elementType.UnwrapLiteralType() ?? elementType).SpecialType;

        if (specialType is SpecialType.System_Int32 or SpecialType.System_Int64)
        {
            var negative = il.DefineLabel();
            var add = il.DefineLabel();
            var wide = specialType == SpecialType.System_Int64;

            void Constant(long value)
            {
                if (wide)
                    il.Emit(OpCodes.Ldc_I8, value);
                else
                    il.Emit(OpCodes.Ldc_I4, (int)value);
            }

            // Test the domain before addition. Both limit-minus-step expressions
            // are representable in their respective sign branches, even for MinValue.
            il.Emit(OpCodes.Ldloc, stepLocal);
            Constant(0);
            il.Emit(OpCodes.Blt, negative);
            il.Emit(OpCodes.Ldloc, currentLocal);
            Constant(wide ? long.MaxValue : int.MaxValue);
            il.Emit(OpCodes.Ldloc, stepLocal);
            il.Emit(OpCodes.Sub);
            il.Emit(OpCodes.Bgt, endLabel);
            il.Emit(OpCodes.Br, add);
            il.MarkLabel(negative);
            il.Emit(OpCodes.Ldloc, currentLocal);
            Constant(wide ? long.MinValue : int.MinValue);
            il.Emit(OpCodes.Ldloc, stepLocal);
            il.Emit(OpCodes.Sub);
            il.Emit(OpCodes.Blt, endLabel);
            il.MarkLabel(add);
        }

        il.Emit(OpCodes.Ldloc, currentLocal);
        il.Emit(OpCodes.Ldloc, stepLocal);
        if (specialType == SpecialType.System_Decimal)
            il.Emit(OpCodes.Call, RuntimeMembers.DecimalAdd);
        else
            il.Emit(OpCodes.Add);

        switch (specialType)
        {
            case SpecialType.System_Byte:
                il.Emit(OpCodes.Conv_U1);
                break;
            case SpecialType.System_SByte:
                il.Emit(OpCodes.Conv_I1);
                break;
            case SpecialType.System_Int16:
                il.Emit(OpCodes.Conv_I2);
                break;
            case SpecialType.System_Char when Compilation.Options.UseUnicodeScalarChar:
                il.Emit(OpCodes.Conv_U4);
                break;
            case SpecialType.System_UInt16:
            case SpecialType.System_Char:
                il.Emit(OpCodes.Conv_U2);
                break;
            case SpecialType.System_UInt32:
                il.Emit(OpCodes.Conv_U4);
                break;
            case SpecialType.System_Int64:
                il.Emit(OpCodes.Conv_I8);
                break;
            case SpecialType.System_UInt64:
                il.Emit(OpCodes.Conv_U8);
                break;
        }

        il.Emit(OpCodes.Stloc, currentLocal);
    }

    private static class RuntimeMembers
    {
        internal static readonly ConstructorInfo InvalidOperation = typeof(InvalidOperationException).GetConstructor([typeof(string)])!;

        internal static readonly MethodInfo DecimalAdd = typeof(decimal).GetMethod(nameof(decimal.Add), [typeof(decimal), typeof(decimal)])!;
    }
}
