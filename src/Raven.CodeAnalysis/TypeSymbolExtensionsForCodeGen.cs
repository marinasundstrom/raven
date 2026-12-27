using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis;

public static class TypeSymbolExtensionsForCodeGen
{
    internal static Type GetClrType(TypeSymbol typeSymbol, CodeGenerator codeGen)
        => ResolveType(typeSymbol, codeGen, treatUnitAsVoid: false, RuntimeTypeUsage.Signature);

    internal static Type GetClrTypeTreatingUnitAsVoid(TypeSymbol typeSymbol, CodeGenerator codeGen)
        => ResolveType(typeSymbol, codeGen, treatUnitAsVoid: true, RuntimeTypeUsage.Signature);

    internal static Type ResolveType(
        TypeSymbol typeSymbol,
        CodeGenerator codeGen,
        bool treatUnitAsVoid,
        RuntimeTypeUsage usage)
        => GetClrTypeInternal(
            typeSymbol,
            codeGen,
            treatUnitAsVoid,
            usage,
            isTopLevel: true,
            visiting: new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance));

    // Keep target-only types in the metadata context. Loading them into the compiler
    // host is neither necessary for persisted emission nor valid for reference assemblies.
    private static bool ContainsEmittedType(Type type)
        => type is System.Reflection.Emit.TypeBuilder or System.Reflection.Emit.GenericTypeParameterBuilder ||
           type.HasElementType && ContainsEmittedType(type.GetElementType()!) ||
           type.IsConstructedGenericType && (ContainsEmittedType(type.GetGenericTypeDefinition()) ||
               type.GetGenericArguments().Any(ContainsEmittedType));

    private static Type? TryGetTargetMetadataType(TypeSymbol symbol)
    {
        // Reference nullability annotates the target type; it must not cause a
        // generic argument to fall back to the compiler host's reflection types.
        if (symbol is TupleTypeSymbol { UnderlyingTupleType: { } tuple })
            return TryGetTargetMetadataType(tuple);
        if (symbol is NullableTypeSymbol nullable &&
            nullable.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType)
            return TryGetTargetMetadataType(nullable.UnderlyingType);
        if (symbol is ArrayTypeSymbol array &&
            TryGetTargetMetadataType(array.ElementType) is { } element)
            return RuntimeTypeSubstitution.MakeArray(array, element);
        if (symbol is PENamedTypeSymbol peType)
            return peType.GetTypeInfo();
        if (symbol is ConstructedNamedTypeSymbol constructed &&
            constructed.ConstructedFrom is NamedTypeSymbol definition &&
            TryGetTargetMetadataType(definition) is { } genericDefinition)
        {
            var symbols = constructed.GetAllTypeArguments();
            // A nongeneric companion case may have a generic union carrier.
            if (!genericDefinition.IsGenericTypeDefinition)
                return symbols.Length == 0 ? genericDefinition : null;

            var arguments = new Type[symbols.Length];
            for (var i = 0; i < symbols.Length; i++)
            {
                if (TryGetTargetMetadataType(symbols[i]) is not { } argument)
                    return null;
                arguments[i] = argument;
            }

            return genericDefinition.MakeGenericType(arguments);
        }
        return null;
    }

    // Keep the definition open until the caller applies the explicit arguments.
    // Only the arguments should see the active method's generic slots.
    private static RuntimeTypeUsage DefinitionUsage(RuntimeTypeUsage usage)
        => usage == RuntimeTypeUsage.MethodBody ? RuntimeTypeUsage.Signature : usage;

    private static Type GetClrTypeInternal(
        TypeSymbol typeSymbol,
        CodeGenerator codeGen,
        bool treatUnitAsVoid,
        RuntimeTypeUsage usage,
        bool isTopLevel,
        HashSet<TypeSymbol> visiting)
    {
        if (typeSymbol == null)
            throw new ArgumentNullException(nameof(typeSymbol));
        if (codeGen == null)
            throw new ArgumentNullException(nameof(codeGen));

        if (!visiting.Add(typeSymbol))
            return ResolveCycleFallback(typeSymbol, codeGen, treatUnitAsVoid, usage, isTopLevel);

        try
        {
            var compilation = codeGen.Compilation;

            if (usage != RuntimeTypeUsage.CustomAttribute && codeGen.UsesTargetMetadata && typeSymbol.SpecialType is (SpecialType.None or >= SpecialType.System_ValueTuple_T1 and <= SpecialType.System_ValueTuple_TRest or SpecialType.System_Threading_Tasks_Task_T or SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T or SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder or SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine) &&
                TryGetTargetMetadataType(typeSymbol) is { } metadataType)
                return metadataType;

            if (typeSymbol.TypeKind == TypeKind.Error)
                return GetSpecialClrType(SpecialType.System_Object, compilation);

            if (typeSymbol.IsAlias && typeSymbol is AliasSymbol { UnderlyingSymbol: TypeSymbol aliasUnderlying })
            {
                return GetClrTypeInternal(aliasUnderlying, codeGen, treatUnitAsVoid, usage, isTopLevel, visiting);
            }
            if (typeSymbol is ConstructedNamedTypeSymbol constructedType)
            {
                if (constructedType.ConstructedFrom is not NamedTypeSymbol definition)
                    throw new InvalidOperationException("Constructed type is missing its original definition.");

                var genericDefinition = GetClrTypeInternal(definition, codeGen, treatUnitAsVoid, DefinitionUsage(usage), isTopLevel: false, visiting);
                var explicitArguments = constructedType.GetExplicitTypeArgumentsForInference();
                var directArguments = constructedType.TypeArguments;
                var allArguments = constructedType.GetAllTypeArguments();
                var preferredArguments = SelectRuntimeTypeArguments(
                    genericDefinition,
                    explicitArguments,
                    directArguments,
                    allArguments);
                ImmutableArray<TypeSymbol> symbolArguments = preferredArguments;
                Type[] arguments;

                if (CodeGenFlags.PrintDebug)
                {
                    PrintDebug(
                        $"[CodeGen:Type] Resolve constructed type {constructedType} from {definition} " +
                        $"(explicitArgs={explicitArguments.Length}, allArgs={allArguments.Length}, chosen={preferredArguments.Length})");
                }

                try
                {
                    arguments = ResolveArguments(preferredArguments, codeGen, treatUnitAsVoid, usage, visiting);
                }
                catch (InvalidOperationException ex) when (ex.Message.StartsWith("Unable to resolve runtime type for type parameter:", StringComparison.Ordinal))
                {
                    // Some metadata constructs can retain method type parameters in explicit arguments.
                    // Retry with normalized arguments that may already be substituted in this context.
                    var normalizedArguments = directArguments;
                    if (normalizedArguments.IsDefaultOrEmpty || normalizedArguments.Length != preferredArguments.Length)
                        throw;

                    symbolArguments = normalizedArguments;
                    arguments = ResolveArguments(normalizedArguments, codeGen, treatUnitAsVoid, usage, visiting);

                    if (CodeGenFlags.PrintDebug)
                    {
                        PrintDebug(
                            $"[CodeGen:Type] Fallback normalized arguments for {constructedType} " +
                            $"(normalizedCount={normalizedArguments.Length})");
                    }
                }

                if (CodeGenFlags.PrintDebug)
                {
                    var debugArgs = symbolArguments.Select(a => a?.ToDisplayString() ?? "<null>");
                    PrintDebug(
                        $"[CodeGen:Type] Projected runtime type {genericDefinition} with args [{string.Join(", ", debugArgs)}] -> " +
                        $"[{string.Join(", ", arguments.Select(a => a?.FullName ?? a?.ToString() ?? "<null>"))}]");
                }

                if (!genericDefinition.IsGenericTypeDefinition && !genericDefinition.ContainsGenericParameters)
                    return genericDefinition;

                if (arguments.Length == 0)
                    return genericDefinition;

                try
                {
                    return genericDefinition.MakeGenericType(arguments);
                }
                catch (ArgumentException) when (codeGen.UsesTargetMetadata && arguments.Any(ContainsEmittedType))
                {
                    // MetadataLoadContext cannot combine its definitions with source
                    // TypeBuilders. Persisted emission only needs the signature here.
                    return Type.MakeGenericSignatureType(genericDefinition, arguments);
                }
            }

            if (typeSymbol is NullableTypeSymbol nullableType)
            {
                var underlying = GetClrTypeInternal(nullableType.UnderlyingType, codeGen, treatUnitAsVoid, usage, isTopLevel: false, visiting);
                if (nullableType.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType)
                    return underlying;

                // Keep closed metadata nullable types in the target context. Mixing
                // a host Nullable<> definition with a metadata argument creates a
                // TypeBuilderInstantiation whose member tokens belong to the host.
                if (codeGen.UsesTargetMetadata &&
                    TryGetTargetMetadataType(nullableType.UnderlyingType) is { } metadataUnderlying &&
                    TryGetTargetMetadataType(compilation.GetSpecialType(SpecialType.System_Nullable_T)) is { } metadataNullable)
                {
                    return metadataNullable.MakeGenericType(metadataUnderlying);
                }

                var nullableDefinition = GetNullableRuntimeType(codeGen.Compilation);
                return nullableDefinition.MakeGenericType(underlying);
            }

            if (typeSymbol is PENamedTypeSymbol namedTypeSymbol)
            {
                var runtimeType = compilation.DotNetHostRuntime.ResolveRuntimeType(namedTypeSymbol);
                if (runtimeType is not null)
                    return runtimeType;

                if (namedTypeSymbol.SpecialType is not SpecialType.None)
                    return GetSpecialClrType(namedTypeSymbol.SpecialType, compilation);

                var metadataName = ((NamedTypeSymbol)namedTypeSymbol).ToFullyQualifiedMetadataName();
                throw new InvalidOperationException($"Unable to resolve runtime type for metadata symbol: {metadataName}");
            }

            if (typeSymbol is TypeParameterSymbol typeParameterSymbol)
            {
                if (codeGen.RuntimeTypeMap.TryResolveTypeParameter(typeParameterSymbol, usage, out var parameterType))
                    return parameterType;

                if (TryResolveRuntimeTypeParameterFallback(typeParameterSymbol, codeGen, out var fallbackType))
                    return fallbackType;

                var original = typeParameterSymbol.OriginalDefinition as TypeParameterSymbol;
                throw new InvalidOperationException(
                    $"Unable to resolve runtime type for type parameter: {typeParameterSymbol.Name}, in {typeParameterSymbol.ContainingSymbol} " +
                    $"[symbolType={typeParameterSymbol.GetType().Name}, ordinal={typeParameterSymbol.Ordinal}, " +
                    $"originalType={(original?.GetType().Name ?? "<null>")}, originalContaining={(original?.ContainingSymbol?.ToString() ?? "<null>")}]");
            }

            if (typeSymbol is ArrayTypeSymbol arrayType)
            {
                var elementClrType = GetClrTypeInternal(arrayType.ElementType, codeGen, treatUnitAsVoid, usage, isTopLevel: false, visiting);
                return RuntimeTypeSubstitution.MakeArray(arrayType, elementClrType);
            }

            if (typeSymbol is RefTypeSymbol refTypeType)
            {
                var elementClrType = GetClrTypeInternal(refTypeType.ElementType, codeGen, treatUnitAsVoid, usage, isTopLevel: false, visiting);
                return elementClrType.MakeByRefType();
            }

            if (typeSymbol is AddressTypeSymbol addressType)
            {
                var elementClrType = GetClrTypeInternal(addressType.ReferencedType, codeGen, treatUnitAsVoid, usage, isTopLevel: false, visiting);
                return elementClrType.MakeByRefType();
            }

            if (typeSymbol is PointerTypeSymbol pointerType)
            {
                // *() is the native void-pointer signature, independently of the
                // value representation selected for ordinary unit storage.
                var elementClrType = pointerType.PointedAtType.SpecialType == SpecialType.System_Unit
                    ? GetSpecialClrType(SpecialType.System_Void, compilation)
                    : GetClrTypeInternal(pointerType.PointedAtType, codeGen, treatUnitAsVoid, usage, isTopLevel: false, visiting);
                return elementClrType.MakePointerType();
            }

            if (typeSymbol is TupleTypeSymbol tupleSymbol)
            {
                var elements = tupleSymbol.TupleElements;
                var elementClrTypes = new Type[elements.Length];
                for (var i = 0; i < elements.Length; i++)
                    elementClrTypes[i] = GetClrTypeInternal(elements[i].Type, codeGen, treatUnitAsVoid, usage, false, visiting);

                return GetValueTupleClrType(elementClrTypes, compilation);
            }

            if (typeSymbol is NullTypeSymbol)
            {
                return GetSpecialClrType(SpecialType.System_Object, compilation);
            }

            if (typeSymbol.SpecialType == SpecialType.System_Unit)
                return ResolveUnitRuntimeType(typeSymbol, compilation, codeGen, treatUnitAsVoid, isTopLevel);

            if (typeSymbol is LiteralTypeSymbol literalType)
            {
                return GetClrTypeInternal(literalType.UnderlyingType, codeGen, treatUnitAsVoid, usage, isTopLevel: false, visiting);
            }

            if (typeSymbol is NamedTypeSymbol named &&
                named is not ConstructedNamedTypeSymbol &&
                named.IsGenericType &&
                !named.IsUnboundGenericType)
            {
                if (named.ConstructedFrom is NamedTypeSymbol definition &&
                    !ReferenceEquals(named, definition))
                {
                    var genericDef = GetClrTypeInternal(definition, codeGen, treatUnitAsVoid, DefinitionUsage(usage), isTopLevel: false, visiting);
                    if (!genericDef.IsGenericTypeDefinition && !genericDef.ContainsGenericParameters)
                    {
                        return genericDef;
                    }

                    return genericDef.MakeGenericType(ResolveArguments(named.TypeArguments, codeGen, treatUnitAsVoid, usage, visiting));
                }
            }

            if (typeSymbol.SpecialType != SpecialType.None)
            {
                return GetSpecialClrType(typeSymbol.SpecialType, compilation);
            }

            if (typeSymbol is NamedTypeSymbol namedType)
            {
                if (codeGen.TryEnsureRuntimeTypeForSymbol(namedType, out var builtType))
                {
                    if (usage == RuntimeTypeUsage.MethodBody &&
                        TryConstructMethodBodyGenericType(namedType, builtType, codeGen, treatUnitAsVoid, visiting, out var constructedBuiltType))
                    {
                        return constructedBuiltType;
                    }

                    return builtType;
                }

                var metadataName = namedType.ToFullyQualifiedMetadataName();

                foreach (var synthesized in compilation.GetSynthesizedAsyncStateMachineTypes())
                {
                    if (!string.Equals(synthesized.ToFullyQualifiedMetadataName(), metadataName, StringComparison.Ordinal))
                        continue;

                    if (codeGen.TryEnsureRuntimeTypeForSymbol(synthesized, out var synthesizedType))
                        return synthesizedType;
                }

                var runtimeType = compilation.DotNetHostRuntime.ResolveRuntimeType(metadataName);
                if (runtimeType is not null)
                    return runtimeType;

                throw new InvalidOperationException($"Unable to resolve runtime type for symbol: {metadataName}");
            }

            throw new NotSupportedException($"Unsupported type symbol: {typeSymbol}");
        }
        finally
        {
            visiting.Remove(typeSymbol);
        }
    }

    private static Type[] ResolveArguments(ImmutableArray<TypeSymbol> symbols, CodeGenerator codeGen,
        bool treatUnitAsVoid, RuntimeTypeUsage usage, HashSet<TypeSymbol> visiting)
    {
        var arguments = new Type[symbols.Length];
        for (var i = 0; i < symbols.Length; i++)
            arguments[i] = GetClrTypeInternal(symbols[i], codeGen, treatUnitAsVoid, usage, false, visiting);
        return arguments;
    }

    internal static ImmutableArray<TypeSymbol> GetRuntimeTypeArguments(NamedTypeSymbol symbol, Type runtimeDefinition)
    {
        var constructed = symbol as ConstructedNamedTypeSymbol
            ?? new ConstructedNamedTypeSymbol(symbol, symbol.TypeArguments);
        return SelectRuntimeTypeArguments(runtimeDefinition,
            constructed.GetExplicitTypeArgumentsForInference(), symbol.TypeArguments, constructed.GetAllTypeArguments());
    }

    private static ImmutableArray<TypeSymbol> SelectRuntimeTypeArguments(
        Type genericDefinition,
        ImmutableArray<TypeSymbol> explicitArguments,
        ImmutableArray<TypeSymbol> directArguments,
        ImmutableArray<TypeSymbol> allArguments)
    {
        if (genericDefinition.IsGenericTypeDefinition || genericDefinition.ContainsGenericParameters)
        {
            var arity = genericDefinition.GetGenericArguments().Length;
            if (!explicitArguments.IsDefaultOrEmpty && explicitArguments.Length == arity)
                return explicitArguments;
            if (!directArguments.IsDefaultOrEmpty && directArguments.Length == arity)
                return directArguments;
            if (!allArguments.IsDefaultOrEmpty && allArguments.Length == arity)
                return allArguments;
        }

        if (!explicitArguments.IsDefaultOrEmpty)
            return explicitArguments;
        if (!directArguments.IsDefaultOrEmpty)
            return directArguments;
        return allArguments.IsDefaultOrEmpty ? ImmutableArray<TypeSymbol>.Empty : allArguments;
    }

    private static Type ResolveCycleFallback(
        TypeSymbol typeSymbol,
        CodeGenerator codeGen,
        bool treatUnitAsVoid,
        RuntimeTypeUsage usage,
        bool isTopLevel)
    {
        if (CodeGenFlags.PrintDebug)
            PrintDebug($"[CodeGen:Type] Cycle fallback for {typeSymbol}");

        if (typeSymbol.SpecialType != SpecialType.None)
            return GetSpecialClrType(typeSymbol.SpecialType, codeGen.Compilation);

        if (typeSymbol is TypeParameterSymbol typeParameter &&
            (codeGen.TryGetRuntimeTypeForTypeParameter(typeParameter, out var parameterType)
             || TryResolveRuntimeTypeParameterFallback(typeParameter, codeGen, out parameterType)))
        {
            return parameterType;
        }

        if (typeSymbol is NamedTypeSymbol named)
        {
            if (codeGen.TryEnsureRuntimeTypeForSymbol(named, out var builtType))
            {
                if (usage == RuntimeTypeUsage.MethodBody &&
                    TryConstructMethodBodyGenericType(named, builtType, codeGen, treatUnitAsVoid, visiting: null, out var constructedBuiltType))
                {
                    return constructedBuiltType;
                }

                return builtType;
            }

            if (named.ConstructedFrom is NamedTypeSymbol definition && !ReferenceEquals(definition, named))
            {
                if (codeGen.TryEnsureRuntimeTypeForSymbol(definition, out var definitionType))
                    return definitionType;
            }
        }

        return ResolveUnitRuntimeType(typeSymbol, codeGen.Compilation, codeGen, treatUnitAsVoid, isTopLevel);
    }

    private static bool TryResolveRuntimeTypeParameterFallback(
        TypeParameterSymbol symbol,
        CodeGenerator codeGen,
        out Type type)
    {
        if (symbol.OwnerKind == TypeParameterOwnerKind.Type &&
            symbol.DeclaringTypeParameterOwner is NamedTypeSymbol containingType)
        {
            var runtimeType = GetClrTypeTreatingUnitAsVoid(containingType, codeGen);
            if (runtimeType.IsGenericType)
            {
                // Prefer constructed arguments when available (e.g. Optional<!!T>), otherwise fall back
                // to generic definition parameters (e.g. Optional<!0>).
                var constructedArguments = runtimeType.GetGenericArguments();
                if ((uint)symbol.Ordinal < (uint)constructedArguments.Length)
                {
                    type = constructedArguments[symbol.Ordinal];
                    PrintDebug($"[CodeGen:TypeParam] Fallback resolved {symbol.Name} from constructed containing type {runtimeType} => {type}");
                    return true;
                }

                var definition = runtimeType.IsGenericTypeDefinition
                    ? runtimeType
                    : runtimeType.GetGenericTypeDefinition();
                var definitionParameters = definition.GetGenericArguments();
                if ((uint)symbol.Ordinal < (uint)definitionParameters.Length)
                {
                    type = definitionParameters[symbol.Ordinal];
                    PrintDebug($"[CodeGen:TypeParam] Fallback resolved {symbol.Name} from generic definition {definition} => {type}");
                    return true;
                }
            }
        }

        type = null!;
        return false;
    }

    private static bool TryConstructMethodBodyGenericType(
        NamedTypeSymbol symbol,
        Type runtimeType,
        CodeGenerator codeGen,
        bool treatUnitAsVoid,
        HashSet<TypeSymbol>? visiting,
        out Type constructedType)
    {
        if (!symbol.IsGenericType ||
            symbol.TypeArguments.IsDefaultOrEmpty ||
            (!runtimeType.IsGenericTypeDefinition && !runtimeType.ContainsGenericParameters))
        {
            constructedType = null!;
            return false;
        }

        var genericDefinition = runtimeType.IsGenericTypeDefinition
            ? runtimeType
            : runtimeType.GetGenericTypeDefinition();
        var symbols = GetRuntimeTypeArguments(symbol, genericDefinition);
        var arguments = ResolveArguments(symbols, codeGen, treatUnitAsVoid, RuntimeTypeUsage.MethodBody,
            visiting ?? new HashSet<TypeSymbol>(ReferenceEqualityComparer.Instance));

        constructedType = genericDefinition.MakeGenericType(arguments);
        return true;
    }

    private static Type GetNullableRuntimeType(Compilation compilation)
    {
        return ResolveRuntimeTypeOrThrow(compilation, "System.Nullable`1");
    }

    private static Type GetSpecialClrType(SpecialType specialType, Compilation compilation)
    {
        static Type FromRuntime(Compilation c, string metadataName) =>
            ResolveRuntimeTypeOrThrow(c, metadataName);

        return specialType switch
        {
            SpecialType.System_Object => FromRuntime(compilation, "System.Object"),
            SpecialType.System_Enum => FromRuntime(compilation, "System.Enum"),
            SpecialType.System_MulticastDelegate => FromRuntime(compilation, "System.MulticastDelegate"),
            SpecialType.System_Delegate => FromRuntime(compilation, "System.Delegate"),
            SpecialType.System_ValueType => FromRuntime(compilation, "System.ValueType"),
            SpecialType.System_Void => FromRuntime(compilation, "System.Void"),
            SpecialType.System_Boolean => FromRuntime(compilation, "System.Boolean"),
            SpecialType.System_Char => FromRuntime(compilation, "System.Char"),
            SpecialType.System_SByte => FromRuntime(compilation, "System.SByte"),
            SpecialType.System_Byte => FromRuntime(compilation, "System.Byte"),
            SpecialType.System_Int16 => FromRuntime(compilation, "System.Int16"),
            SpecialType.System_UInt16 => FromRuntime(compilation, "System.UInt16"),
            SpecialType.System_Int32 => FromRuntime(compilation, "System.Int32"),
            SpecialType.System_UInt32 => FromRuntime(compilation, "System.UInt32"),
            SpecialType.System_Int64 => FromRuntime(compilation, "System.Int64"),
            SpecialType.System_UInt64 => FromRuntime(compilation, "System.UInt64"),
            SpecialType.System_Decimal => FromRuntime(compilation, "System.Decimal"),
            SpecialType.System_Single => FromRuntime(compilation, "System.Single"),
            SpecialType.System_Double => FromRuntime(compilation, "System.Double"),
            SpecialType.System_String => FromRuntime(compilation, "System.String"),
            SpecialType.System_IntPtr => FromRuntime(compilation, "System.IntPtr"),
            SpecialType.System_UIntPtr => FromRuntime(compilation, "System.UIntPtr"),
            SpecialType.System_Array => FromRuntime(compilation, "System.Array"),
            SpecialType.System_Type => FromRuntime(compilation, "System.Type"),
            SpecialType.System_DateTime => FromRuntime(compilation, "System.DateTime"),
            SpecialType.System_Collections_IEnumerable => FromRuntime(compilation, "System.Collections.IEnumerable"),
            SpecialType.System_Collections_Generic_IEnumerable_T => FromRuntime(compilation, "System.Collections.Generic.IEnumerable`1"),
            SpecialType.System_Collections_Generic_IList_T => FromRuntime(compilation, "System.Collections.Generic.IList`1"),
            SpecialType.System_Collections_Generic_ICollection_T => FromRuntime(compilation, "System.Collections.Generic.ICollection`1"),
            SpecialType.System_Collections_IEnumerator => FromRuntime(compilation, "System.Collections.IEnumerator"),
            SpecialType.System_Collections_Generic_IEnumerator_T => FromRuntime(compilation, "System.Collections.Generic.IEnumerator`1"),
            SpecialType.System_Nullable_T => FromRuntime(compilation, "System.Nullable`1"),
            SpecialType.System_Runtime_CompilerServices_IsVolatile => FromRuntime(compilation, "System.Runtime.CompilerServices.IsVolatile"),
            SpecialType.System_IDisposable => FromRuntime(compilation, "System.IDisposable"),
            SpecialType.System_TypedReference => FromRuntime(compilation, "System.TypedReference"),
            SpecialType.System_ArgIterator => FromRuntime(compilation, "System.ArgIterator"),
            SpecialType.System_RuntimeArgumentHandle => FromRuntime(compilation, "System.RuntimeArgumentHandle"),
            SpecialType.System_RuntimeFieldHandle => FromRuntime(compilation, "System.RuntimeFieldHandle"),
            SpecialType.System_RuntimeMethodHandle => FromRuntime(compilation, "System.RuntimeMethodHandle"),
            SpecialType.System_RuntimeTypeHandle => FromRuntime(compilation, "System.RuntimeTypeHandle"),
            SpecialType.System_IAsyncResult => FromRuntime(compilation, "System.IAsyncResult"),
            SpecialType.System_AsyncCallback => FromRuntime(compilation, "System.AsyncCallback"),
            SpecialType.System_Runtime_CompilerServices_AsyncVoidMethodBuilder => FromRuntime(compilation, "System.Runtime.CompilerServices.AsyncVoidMethodBuilder"),
            SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder => FromRuntime(compilation, "System.Runtime.CompilerServices.AsyncTaskMethodBuilder"),
            SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T => FromRuntime(compilation, "System.Runtime.CompilerServices.AsyncTaskMethodBuilder`1"),
            SpecialType.System_Runtime_CompilerServices_AsyncStateMachineAttribute => FromRuntime(compilation, "System.Runtime.CompilerServices.AsyncStateMachineAttribute"),
            SpecialType.System_Runtime_CompilerServices_IteratorStateMachineAttribute => FromRuntime(compilation, "System.Runtime.CompilerServices.IteratorStateMachineAttribute"),
            SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine => FromRuntime(compilation, compilation.RuntimeAsyncStateMachineTypeName),
            SpecialType.System_Threading_Tasks_Task => FromRuntime(compilation, "System.Threading.Tasks.Task"),
            SpecialType.System_Threading_Tasks_Task_T => FromRuntime(compilation, "System.Threading.Tasks.Task`1"),
            SpecialType.System_Runtime_InteropServices_WindowsRuntime_EventRegistrationToken => FromRuntime(compilation, "System.Runtime.InteropServices.WindowsRuntime.EventRegistrationToken"),
            SpecialType.System_Runtime_InteropServices_WindowsRuntime_EventRegistrationTokenTable_T => FromRuntime(compilation, "System.Runtime.InteropServices.WindowsRuntime.EventRegistrationTokenTable`1"),
            SpecialType.System_Exception => FromRuntime(compilation, "System.Exception"),
            SpecialType.System_ValueTuple_T1 => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`1"),
            SpecialType.System_ValueTuple_T2 => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`2"),
            SpecialType.System_ValueTuple_T3 => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`3"),
            SpecialType.System_ValueTuple_T4 => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`4"),
            SpecialType.System_ValueTuple_T5 => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`5"),
            SpecialType.System_ValueTuple_T6 => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`6"),
            SpecialType.System_ValueTuple_T7 => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`7"),
            SpecialType.System_ValueTuple_TRest => FromRuntime(compilation, $"{compilation.RuntimeTupleTypeName}`8"),
            SpecialType.System_Unit => FromRuntime(compilation, "System.Void"),
            _ => throw new NotSupportedException($"Unsupported special type: {specialType}")
        };
    }

    internal static Type GetValueTupleClrType(Type[] elementClrTypes, Compilation compilation)
    {
        var name = compilation.RuntimeTupleTypeName;
        var count = elementClrTypes.Length;
        if (count == 0)
            return ResolveRuntimeTypeOrThrow(compilation, name);

        // Build the innermost group first. Every outer group holds seven items and Rest.
        var offset = ((count - 1) / 7) * 7;
        var size = count - offset;
        var definition = ResolveRuntimeTypeOrThrow(compilation, $"{name}`{size}");
        if (offset == 0)
            return definition.MakeGenericType(elementClrTypes);

        var tail = new Type[size];
        Array.Copy(elementClrTypes, offset, tail, 0, size);
        var tuple = definition.MakeGenericType(tail);
        var outer = ResolveRuntimeTypeOrThrow(compilation, $"{name}`8");
        while (offset > 0)
        {
            offset -= 7;
            var arguments = new Type[8];
            Array.Copy(elementClrTypes, offset, arguments, 0, 7);
            arguments[7] = tuple;
            tuple = outer.MakeGenericType(arguments);
        }

        return tuple;
    }

    private static Type ResolveRuntimeTypeOrThrow(Compilation compilation, string metadataName)
    {
        return compilation.DotNetHostRuntime.ResolveRuntimeType(metadataName)
            ?? throw new InvalidOperationException($"Type '{metadataName}' not found in runtime assemblies.");
    }

    private static Type ResolveUnitRuntimeType(
        TypeSymbol unitSymbol,
        Compilation compilation,
        CodeGenerator codeGen,
        bool treatUnitAsVoid,
        bool isTopLevel)
    {
        if (treatUnitAsVoid && isTopLevel)
            return GetSpecialClrType(SpecialType.System_Void, compilation);

        if (IsCompilationUnitType(unitSymbol, compilation))
        {
            if (codeGen.UnitType is null)
                throw new InvalidOperationException("Unit type was not emitted.");

            return codeGen.UnitType;
        }

        return GetSpecialClrType(SpecialType.System_Void, compilation);
    }

    private static bool IsCompilationUnitType(TypeSymbol unitSymbol, Compilation compilation)
    {
        if (unitSymbol is UnitTypeSymbol)
            return true;

        if (SymbolEqualityComparer.Default.Equals(unitSymbol, compilation.UnitTypeSymbol))
            return true;

        if (unitSymbol is NamedTypeSymbol named)
        {
            var original = named.OriginalDefinition;
            if (original is not null && SymbolEqualityComparer.Default.Equals(original, compilation.UnitTypeSymbol))
                return true;
        }

        return false;
    }
}
