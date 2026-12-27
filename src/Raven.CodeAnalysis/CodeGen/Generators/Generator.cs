using System;
using System.Collections.Generic;
using System.Linq;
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
        if (type is TypeBuilder typeBuilder && typeBuilder.ContainsGenericParameters)
        {
            var parameters = typeBuilder.GetGenericArguments();
            return parameters.Length == 0 ? typeBuilder : typeBuilder.MakeGenericType(parameters);
        }

        if (type.IsGenericTypeDefinition)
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
        ILGenerator.Emit(OpCodes.Newobj, typeof(InvalidOperationException).GetConstructor([typeof(string)])!);
        ILGenerator.Emit(OpCodes.Throw);
    }

    protected internal void EmitConversion(TypeSymbol from, TypeSymbol to, Conversion conversion, bool isChecked = false)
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

        if (from.SpecialType == SpecialType.System_Object &&
            to is NamedTypeSymbol destinationCarrierFromObject &&
            destinationCarrierFromObject.TryGetUnion() is UnionSymbol destinationDiscriminatedUnion &&
            (conversion.IsUnboxing || conversion.IsReference) &&
            EmitObjectToDiscriminatedUnionConversion(destinationCarrierFromObject, destinationDiscriminatedUnion))
        {
            return;
        }

        if (conversion.IsUnion)
        {
            if (conversion.IsImplicit && UnionFacts.IsStandardCarrierWidening(from, to))
            {
                EmitStandardUnionWidening((NamedTypeSymbol)from, (NamedTypeSymbol)to);
                return;
            }

            if (!conversion.IsImplicit &&
                from is NamedTypeSymbol sourceNamedUnion &&
                sourceNamedUnion.TryGetUnion() is not null &&
                EmitExplicitUnionExtraction(sourceNamedUnion, to))
            {
                return;
            }

            if (conversion.MethodSymbol is { } factory)
            {
                var parameter = factory.Parameters[0];
                var argumentType = parameter.GetByRefElementType();
                PrepareUnionConstructorArgument(from, argumentType);
                if (parameter.RefKind == RefKind.In)
                {
                    var argument = ILGenerator.DeclareLocal(ResolveClrType(argumentType));
                    ILGenerator.Emit(OpCodes.Stloc, argument);
                    ILGenerator.Emit(OpCodes.Ldloca, argument);
                }
                if (factory.IsAbstract)
                    ILGenerator.Emit(OpCodes.Constrained, toClrType);
                ILGenerator.Emit(OpCodes.Call, GetMethodInfo(factory));
                return;
            }

            ConstructorInfo? runtimeConstructor = null;
            try
            {
                runtimeConstructor = toClrType.GetConstructor(
                    BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic,
                    binder: null,
                    types: new[] { fromClrType },
                    modifiers: null);
            }
            catch (NotSupportedException)
            {
                runtimeConstructor = null;
            }

            if (runtimeConstructor is not null)
            {
                ILGenerator.Emit(OpCodes.Newobj, runtimeConstructor);
                return;
            }

            if (conversion.ConstructorSymbol is not null)
            {
                PrepareUnionConstructorArgument(from, conversion.ConstructorSymbol.Parameters[0].Type);
                ILGenerator.Emit(OpCodes.Newobj, GetConstructorInfo(conversion.ConstructorSymbol));
                return;
            }

            if (IsDynamicBuilderType(toClrType) || IsDynamicBuilderType(fromClrType))
            {
                if (fromClrType == toClrType)
                    return;

                throw new NotSupportedException("Discriminated-union constructor not found.");
            }

            if (fromClrType == toClrType)
                return;
        }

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

    private void PrepareUnionConstructorArgument(TypeSymbol from, TypeSymbol parameterType)
    {
        if (from.TypeKind == TypeKind.Null &&
            parameterType is NullableTypeSymbol nullableParameter &&
            nullableParameter.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
        {
            ILGenerator.Emit(OpCodes.Pop);
            EmitDefaultValue(parameterType);
            return;
        }

        if (SymbolEqualityComparer.Default.Equals(from, parameterType))
            return;

        var parameterConversion = Compilation.ClassifyConversion(from, parameterType, includeUserDefined: false);
        if (parameterConversion.Exists && !parameterConversion.IsIdentity)
            EmitConversion(from, parameterType, parameterConversion);
    }

    private void EmitStandardUnionWidening(NamedTypeSymbol source, NamedTypeSymbol destination)
    {
        var sourceClr = ResolveClrType(source);
        var sourceLocal = ILGenerator.DeclareLocal(sourceClr);
        var done = ILGenerator.DefineLabel();
        ILGenerator.Emit(OpCodes.Stloc, sourceLocal);
        var provider = UnionFacts.GetMemberProvider(source);
        foreach (var part in source.TypeArguments.Distinct<TypeSymbol>(SymbolEqualityComparer.Default))
        {
            var extractor = (provider ?? source).GetMembers("TryGetValue").OfType<MethodSymbol>()
                .First(method => !method.IsStatic && method.Parameters.Length == 1 &&
                    method.Parameters[0].RefKind == RefKind.Out &&
                    SymbolEqualityComparer.Default.Equals(method.Parameters[0].GetByRefElementType(), part));
            var payload = ILGenerator.DeclareLocal(ResolveClrType(part));
            var next = ILGenerator.DefineLabel();
            ILGenerator.Emit(OpCodes.Ldloca, sourceLocal);
            ILGenerator.Emit(OpCodes.Ldloca, payload);
            if (provider is not null)
                ILGenerator.Emit(OpCodes.Constrained, sourceClr);
            ILGenerator.Emit(provider is null ? OpCodes.Call : OpCodes.Callvirt, GetMethodInfo(extractor));
            ILGenerator.Emit(OpCodes.Brfalse, next);
            ILGenerator.Emit(OpCodes.Ldloc, payload);
            EmitConversion(part, destination, Compilation.ClassifyConversion(part, destination));
            ILGenerator.Emit(OpCodes.Br, done);
            ILGenerator.MarkLabel(next);
        }

        // A default carrier has no active alternative. Preserve that state rather
        // than inventing a payload or selecting the destination's first variant.
        EmitDefaultValue(destination);
        ILGenerator.MarkLabel(done);
    }

    private bool EmitExplicitUnionExtraction(NamedTypeSymbol unionType, TypeSymbol memberType)
    {
        var provider = UnionFacts.GetMemberProvider(unionType);
        var tryGetMethod = DiscriminatedUnionConversion.FindExtractor(provider ?? unionType, memberType);
        if (tryGetMethod is null)
            return false;

        var unionClrType = ResolveClrType(unionType);
        var unionLocal = ILGenerator.DeclareLocal(unionClrType);
        var memberClrType = ResolveClrType(memberType);
        var valueLocal = ILGenerator.DeclareLocal(memberClrType);
        var successLabel = ILGenerator.DefineLabel();

        ILGenerator.Emit(OpCodes.Stloc, unionLocal);
        ILGenerator.Emit(unionClrType.IsValueType ? OpCodes.Ldloca : OpCodes.Ldloc, unionLocal);
        ILGenerator.Emit(OpCodes.Ldloca, valueLocal);
        if (provider is not null && unionClrType.IsValueType)
            ILGenerator.Emit(OpCodes.Constrained, unionClrType);
        ILGenerator.Emit(provider is not null ? OpCodes.Callvirt : OpCodes.Call, GetMethodInfo(tryGetMethod));
        ILGenerator.Emit(OpCodes.Brtrue, successLabel);

        var invalidCastCtor = typeof(InvalidCastException).GetConstructor(Type.EmptyTypes)
            ?? throw new InvalidOperationException("Missing InvalidCastException constructor.");
        ILGenerator.Emit(OpCodes.Newobj, invalidCastCtor);
        ILGenerator.Emit(OpCodes.Throw);

        ILGenerator.MarkLabel(successLabel);
        ILGenerator.Emit(OpCodes.Ldloc, valueLocal);
        return true;
    }

    private bool EmitObjectToDiscriminatedUnionConversion(NamedTypeSymbol destinationNamedUnion, UnionSymbol destinationUnion)
    {
        var variantConversions = new List<(TypeSymbol VariantType, Conversion Conversion)>(destinationUnion.Variants.Length);
        foreach (var variant in destinationUnion.Variants)
        {
            var variantType = (TypeSymbol)variant;
            var conversion = Compilation.ClassifyConversion(variantType, destinationNamedUnion);
            if (!conversion.Exists || !conversion.IsImplicit)
                continue;

            variantConversions.Add((variantType, conversion));
        }

        if (variantConversions.Count == 0)
            return false;

        var destinationClrType = ResolveClrType(destinationNamedUnion);
        var boxedSourceLocal = ILGenerator.DeclareLocal(typeof(object));
        var endLabel = ILGenerator.DefineLabel();
        var failedLabel = ILGenerator.DefineLabel();
        ILGenerator.Emit(OpCodes.Stloc, boxedSourceLocal);

        var objectGetType = typeof(object).GetMethod(nameof(object.GetType), Type.EmptyTypes)
            ?? throw new InvalidOperationException("Missing System.Object.GetType method.");
        var typeFromHandle = typeof(Type).GetMethod(nameof(Type.GetTypeFromHandle), BindingFlags.Public | BindingFlags.Static, binder: null, types: [typeof(RuntimeTypeHandle)], modifiers: null)
            ?? throw new InvalidOperationException("Missing System.Type.GetTypeFromHandle method.");
        var typeEquality = typeof(Type).GetMethod("op_Equality", BindingFlags.Public | BindingFlags.Static, binder: null, types: [typeof(Type), typeof(Type)], modifiers: null)
            ?? throw new InvalidOperationException("Missing System.Type.op_Equality method.");

        var afterDestinationLabel = ILGenerator.DefineLabel();
        ILGenerator.Emit(OpCodes.Ldloc, boxedSourceLocal);
        ILGenerator.Emit(OpCodes.Brfalse, afterDestinationLabel);
        ILGenerator.Emit(OpCodes.Ldloc, boxedSourceLocal);
        ILGenerator.Emit(OpCodes.Callvirt, objectGetType);
        ILGenerator.Emit(OpCodes.Ldtoken, destinationClrType);
        ILGenerator.Emit(OpCodes.Call, typeFromHandle);
        ILGenerator.Emit(OpCodes.Call, typeEquality);
        ILGenerator.Emit(OpCodes.Brfalse, afterDestinationLabel);
        ILGenerator.Emit(OpCodes.Ldloc, boxedSourceLocal);
        ILGenerator.Emit(destinationClrType.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, destinationClrType);
        ILGenerator.Emit(OpCodes.Br, endLabel);
        ILGenerator.MarkLabel(afterDestinationLabel);

        foreach (var (variantType, conversion) in variantConversions)
        {
            var variantClrType = ResolveClrType(variantType);
            var nextVariantLabel = ILGenerator.DefineLabel();

            ILGenerator.Emit(OpCodes.Ldloc, boxedSourceLocal);
            ILGenerator.Emit(OpCodes.Brfalse, nextVariantLabel);
            ILGenerator.Emit(OpCodes.Ldloc, boxedSourceLocal);
            ILGenerator.Emit(OpCodes.Callvirt, objectGetType);
            ILGenerator.Emit(OpCodes.Ldtoken, variantClrType);
            ILGenerator.Emit(OpCodes.Call, typeFromHandle);
            ILGenerator.Emit(OpCodes.Call, typeEquality);
            ILGenerator.Emit(OpCodes.Brfalse, nextVariantLabel);

            ILGenerator.Emit(OpCodes.Ldloc, boxedSourceLocal);
            ILGenerator.Emit(variantClrType.IsValueType ? OpCodes.Unbox_Any : OpCodes.Castclass, variantClrType);
            EmitConversion(variantType, destinationNamedUnion, conversion);
            ILGenerator.Emit(OpCodes.Br, endLabel);
            ILGenerator.MarkLabel(nextVariantLabel);
        }

        ILGenerator.Emit(OpCodes.Br, failedLabel);
        ILGenerator.MarkLabel(failedLabel);

        var invalidCastCtor = typeof(InvalidCastException).GetConstructor(Type.EmptyTypes)
            ?? throw new InvalidOperationException("Missing InvalidCastException default constructor.");
        ILGenerator.Emit(OpCodes.Newobj, invalidCastCtor);
        ILGenerator.Emit(OpCodes.Throw);

        ILGenerator.MarkLabel(endLabel);
        return true;
    }

    protected void EmitDefaultValue(TypeSymbol type)
    {
        if (type is PointerTypeSymbol)
        {
            ILGenerator.Emit(OpCodes.Ldc_I4_0);
            ILGenerator.Emit(OpCodes.Conv_U);
            return;
        }

        if (type.GetNonNullableType() is TypeParameterSymbol)
        {
            EmitDefaultValueWithInitObj(type);
            return;
        }

        if (type.IsValueType)
        {
            EmitDefaultValueWithInitObj(type);
            return;
        }

        ILGenerator.Emit(OpCodes.Ldnull);
    }

    protected void EmitDefaultValueWithInitObj(TypeSymbol type)
    {
        var clr = ResolveClrType(type);
        var local = ILGenerator.DeclareLocal(clr);
        ILGenerator.Emit(OpCodes.Ldloca, local);
        ILGenerator.Emit(OpCodes.Initobj, clr);
        ILGenerator.Emit(OpCodes.Ldloc, local);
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
        if (MethodGenerator.MethodSymbol.ContainingType is SynthesizedAsyncStateMachineTypeSymbol asyncStateMachine)
            return asyncStateMachine.SubstituteAsyncMethodTypeParameters(methodSymbol);

        if (MethodGenerator.MethodSymbol.ContainingType is ConstructedNamedTypeSymbol { ConstructedFrom: SynthesizedAsyncStateMachineTypeSymbol constructedAsyncStateMachine })
            return constructedAsyncStateMachine.SubstituteAsyncMethodTypeParameters(methodSymbol);

        return methodSymbol;
    }

    private static bool IsDynamicBuilderType(Type type)
    {
        var fullName = type.FullName;
        return fullName is not null &&
               fullName.StartsWith("System.Reflection.Emit.TypeBuilder", StringComparison.Ordinal);
    }

    private static bool ParameterMatchesSource(TypeSymbol parameterType, TypeSymbol sourceType)
    {
        if (SymbolEqualityComparer.Default.Equals(parameterType, sourceType))
            return true;

        if (parameterType.MetadataIdentityEquals(sourceType))
            return true;

        if (parameterType is NamedTypeSymbol parameterNamed &&
            sourceType is NamedTypeSymbol sourceNamed &&
            SymbolEqualityComparer.Default.Equals(parameterNamed.OriginalDefinition, sourceNamed.OriginalDefinition))
        {
            return true;
        }

        return false;
    }
    protected void EmitRangeLoopIncrement(TypeSymbol elementType, IILocal currentLocal, IILocal stepLocal, ILLabel endLabel)
    {
        var specialType = (elementType.UnwrapLiteralType() ?? elementType).SpecialType;

        if (specialType is SpecialType.System_Int32 or SpecialType.System_Int64)
        {
            var negative = ILGenerator.DefineLabel();
            var add = ILGenerator.DefineLabel();
            void Constant(long value)
            {
                if (specialType == SpecialType.System_Int64) ILGenerator.Emit(OpCodes.Ldc_I8, value);
                else ILGenerator.Emit(OpCodes.Ldc_I4, (int)value);
            }
            // Test the domain before addition. Both limit-minus-step expressions
            // are representable in their respective sign branches, even for MinValue.
            ILGenerator.Emit(OpCodes.Ldloc, stepLocal);
            Constant(0);
            ILGenerator.Emit(OpCodes.Blt, negative);
            ILGenerator.Emit(OpCodes.Ldloc, currentLocal);
            Constant(specialType == SpecialType.System_Int64 ? long.MaxValue : int.MaxValue);
            ILGenerator.Emit(OpCodes.Ldloc, stepLocal);
            ILGenerator.Emit(OpCodes.Sub);
            ILGenerator.Emit(OpCodes.Bgt, endLabel);
            ILGenerator.Emit(OpCodes.Br, add);
            ILGenerator.MarkLabel(negative);
            ILGenerator.Emit(OpCodes.Ldloc, currentLocal);
            Constant(specialType == SpecialType.System_Int64 ? long.MinValue : int.MinValue);
            ILGenerator.Emit(OpCodes.Ldloc, stepLocal);
            ILGenerator.Emit(OpCodes.Sub);
            ILGenerator.Emit(OpCodes.Blt, endLabel);
            ILGenerator.MarkLabel(add);
        }

        if (specialType == SpecialType.System_Decimal)
        {
            ILGenerator.Emit(OpCodes.Ldloc, currentLocal);
            ILGenerator.Emit(OpCodes.Ldloc, stepLocal);

            var addMethod = typeof(decimal).GetMethod(
                nameof(decimal.Add),
                BindingFlags.Public | BindingFlags.Static,
                binder: null,
                [typeof(decimal), typeof(decimal)],
                modifiers: null)
                ?? throw new InvalidOperationException("Failed to resolve decimal.Add(decimal, decimal).");

            ILGenerator.Emit(OpCodes.Call, addMethod);
            ILGenerator.Emit(OpCodes.Stloc, currentLocal);
            return;
        }

        ILGenerator.Emit(OpCodes.Ldloc, currentLocal);
        ILGenerator.Emit(OpCodes.Ldloc, stepLocal);
        ILGenerator.Emit(OpCodes.Add);

        switch (specialType)
        {
            case SpecialType.System_Byte:
                ILGenerator.Emit(OpCodes.Conv_U1);
                break;
            case SpecialType.System_SByte:
                ILGenerator.Emit(OpCodes.Conv_I1);
                break;
            case SpecialType.System_Int16:
                ILGenerator.Emit(OpCodes.Conv_I2);
                break;
            case SpecialType.System_Char when Compilation.Options.UseUnicodeScalarChar:
                ILGenerator.Emit(OpCodes.Conv_U4);
                break;
            case SpecialType.System_UInt16:
            case SpecialType.System_Char:
                ILGenerator.Emit(OpCodes.Conv_U2);
                break;
            case SpecialType.System_UInt32:
                ILGenerator.Emit(OpCodes.Conv_U4);
                break;
            case SpecialType.System_Int64:
                ILGenerator.Emit(OpCodes.Conv_I8);
                break;
            case SpecialType.System_UInt64:
                ILGenerator.Emit(OpCodes.Conv_U8);
                break;
        }

        ILGenerator.Emit(OpCodes.Stloc, currentLocal);
    }

}
