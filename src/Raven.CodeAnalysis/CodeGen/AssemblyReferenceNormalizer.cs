using Mono.Cecil;
using Mono.Cecil.Cil;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class AssemblyReferenceNormalizer
{
    private static readonly byte[] SystemRuntimePublicKeyToken = [0xb0, 0x3f, 0x5f, 0x7f, 0x11, 0xd5, 0x0a, 0x3a];
    private static readonly string[] KeepCoreLibNamespacePrefixes =
    [
        "System.Collections"
    ];
    private static readonly HashSet<string> KeepCoreLibTypeNames =
    [
        "System.Threading.Monitor"
    ];

    internal static void NormalizeCoreLibReference(
        Stream peInput,
        Stream peOutput,
        IAssemblyResolver? assemblyResolver = null,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences = null,
        IReadOnlyDictionary<string, MetadataMethodProxy>? metadataMethodProxies = null,
        Stream? pdbInput = null,
        Stream? pdbOutput = null,
        IReadOnlyDictionary<string, FieldSymbol>? metadataFieldProxies = null,
        RuntimeUnitContract? unitContract = null,
        Func<string, AssemblyNameReference?>? resolveTargetTypeScope = null,
        bool restoreArrayAccessors = false)
    {
        if (peInput is null)
            throw new ArgumentNullException(nameof(peInput));
        if (peOutput is null)
            throw new ArgumentNullException(nameof(peOutput));

        peInput.Position = 0;

        var readerParameters = new ReaderParameters
        {
            InMemory = true,
            ReadingMode = ReadingMode.Deferred
        };
        ConfigureSymbols(readerParameters, pdbInput, pdbOutput);
        if (assemblyResolver is not null)
            readerParameters.AssemblyResolver = assemblyResolver;

        var assembly = AssemblyDefinition.ReadAssembly(peInput, readerParameters);

        var module = assembly.MainModule;
        if (unitContract is { MapClrVoidToUnit: true })
        {
            if (targetReferences is null || !targetReferences.TryGetValue(unitContract.AssemblyName, out var unitScope))
                throw new InvalidOperationException("The configured unit assembly identity is missing.");
            RuntimeUnitProjection.Apply(module, unitContract, unitScope);
        }
        var repairedEnumFields = RestoreEnumBackingFieldFlags(module);
        var rewroteMetadataMethods = metadataMethodProxies is { Count: > 0 } || metadataFieldProxies is { Count: > 0 };
        RewriteMetadataMethodProxies(module, metadataMethodProxies, targetReferences);
        RewriteMetadataFieldProxies(module, metadataFieldProxies, targetReferences);
        if (restoreArrayAccessors)
            RestoreArrayAccessors(module);
        RetargetKeptCoreLibraryTypeScopes(module, targetReferences);
        var retargetedRuntimeTypes = RetargetRuntimeTypesToDeclaredScopes(module, resolveTargetTypeScope);
        var coreLibRefs = module.AssemblyReferences
            .Where(reference => string.Equals(reference.Name, "System.Private.CoreLib", StringComparison.OrdinalIgnoreCase))
            .ToArray();

        if (coreLibRefs.Length == 0)
        {
            if (restoreArrayAccessors || repairedEnumFields || rewroteMetadataMethods || retargetedRuntimeTypes || unitContract is not null || targetReferences is { Count: > 0 })
            {
                RetargetAssemblyIdentities(module, targetReferences);
                assembly.Write(peOutput, CreateWriterParameters(pdbOutput));
                return;
            }

            peInput.Position = 0;
            peInput.CopyTo(peOutput);
            CopySymbols(pdbInput, pdbOutput);
            return;
        }

        var runtimeRef = module.AssemblyReferences
            .FirstOrDefault(reference => string.Equals(reference.Name, "System.Runtime", StringComparison.OrdinalIgnoreCase));

        foreach (var coreLibRef in coreLibRefs)
        {
            runtimeRef ??= CreateSystemRuntimeReference(coreLibRef);
            RewriteReferenceScope(module, coreLibRef, runtimeRef);

            if (!ModuleStillUsesReference(module, coreLibRef))
                module.AssemblyReferences.Remove(coreLibRef);
        }

        if (!module.AssemblyReferences.Contains(runtimeRef))
            module.AssemblyReferences.Add(runtimeRef);

        RetargetAssemblyIdentities(module, targetReferences);
        assembly.Write(peOutput, CreateWriterParameters(pdbOutput));
    }

    internal static void RetargetAssemblyReferences(
        Stream peInput,
        Stream peOutput,
        IReadOnlyDictionary<string, AssemblyNameReference> targetReferences,
        IAssemblyResolver? assemblyResolver = null,
        Stream? pdbInput = null,
        Stream? pdbOutput = null)
    {
        ArgumentNullException.ThrowIfNull(peInput);
        ArgumentNullException.ThrowIfNull(peOutput);
        ArgumentNullException.ThrowIfNull(targetReferences);

        peInput.Position = 0;
        var readerParameters = new ReaderParameters
        {
            InMemory = true,
            ReadingMode = ReadingMode.Deferred
        };
        ConfigureSymbols(readerParameters, pdbInput, pdbOutput);
        if (assemblyResolver is not null)
            readerParameters.AssemblyResolver = assemblyResolver;

        var assembly = AssemblyDefinition.ReadAssembly(peInput, readerParameters);
        RetargetAssemblyIdentities(assembly.MainModule, targetReferences);
        assembly.Write(peOutput, CreateWriterParameters(pdbOutput));
    }

    internal static void RetargetCoreLibraryReference(
        Stream peInput,
        Stream peOutput,
        AssemblyNameReference targetCoreLibrary,
        IAssemblyResolver? assemblyResolver = null,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences = null,
        IReadOnlyDictionary<string, MetadataMethodProxy>? metadataMethodProxies = null,
        Stream? pdbInput = null,
        Stream? pdbOutput = null,
        IReadOnlyDictionary<string, FieldSymbol>? metadataFieldProxies = null,
        RuntimeUnitContract? unitContract = null,
        bool restoreArrayAccessors = false)
    {
        ArgumentNullException.ThrowIfNull(peInput);
        ArgumentNullException.ThrowIfNull(peOutput);
        ArgumentNullException.ThrowIfNull(targetCoreLibrary);

        peInput.Position = 0;

        var readerParameters = new ReaderParameters
        {
            InMemory = true,
            ReadingMode = ReadingMode.Deferred
        };
        ConfigureSymbols(readerParameters, pdbInput, pdbOutput);
        if (assemblyResolver is not null)
            readerParameters.AssemblyResolver = assemblyResolver;

        var assembly = AssemblyDefinition.ReadAssembly(peInput, readerParameters);
        var module = assembly.MainModule;
        RestoreEnumBackingFieldFlags(module);
        RewriteMetadataMethodProxies(module, metadataMethodProxies, targetReferences);
        RewriteMetadataFieldProxies(module, metadataFieldProxies, targetReferences);
        if (restoreArrayAccessors)
            RestoreArrayAccessors(module);
        RuntimeUnitProjection.Apply(module, unitContract, targetCoreLibrary);
        RetargetAssemblyIdentities(module, targetReferences);
        var targetReference = module.AssemblyReferences.FirstOrDefault(reference =>
            string.Equals(reference.FullName, targetCoreLibrary.FullName, StringComparison.OrdinalIgnoreCase));
        targetReference ??= CloneAssemblyReference(targetCoreLibrary);

        var sourceReferences = module.AssemblyReferences
            .Where(reference =>
                !ReferenceEquals(reference, targetReference) &&
                (string.Equals(reference.Name, "System.Private.CoreLib", StringComparison.OrdinalIgnoreCase) ||
                 string.Equals(reference.Name, "System.Runtime", StringComparison.OrdinalIgnoreCase)))
            .ToArray();

        foreach (var sourceReference in sourceReferences)
        {
            RewriteReferenceScope(module, sourceReference, targetReference, rewriteAll: true);

            if (!ModuleStillUsesReference(module, sourceReference))
                module.AssemblyReferences.Remove(sourceReference);
        }

        if (sourceReferences.Length > 0 && !module.AssemblyReferences.Contains(targetReference))
            module.AssemblyReferences.Add(targetReference);

        assembly.Write(peOutput, CreateWriterParameters(pdbOutput));
    }

    // PersistedAssemblyBuilder encodes rank-one ARRAY as SZARRAY. Raven emits
    // these accessor calls only for non-vectors. Never mutate a shared TypeSpec.
    private static void RestoreArrayAccessors(ModuleDefinition module)
    {
        foreach (var member in EnumerateMemberReferences(module))
        {
            if (member is MethodReference { Name: "Get" or "Set" or "Address", DeclaringType: ArrayType { IsVector: true } array })
                member.DeclaringType = NonVectorArray(array.ElementType);
        }
    }

    private static ArrayType NonVectorArray(TypeReference element)
    {
        var result = new ArrayType(element);
        result.Dimensions[0] = new ArrayDimension(0, null);
        return result;
    }

    private static void RewriteMetadataFieldProxies(
        ModuleDefinition module,
        IReadOnlyDictionary<string, FieldSymbol>? proxies,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences)
    {
        if (proxies is null || proxies.Count == 0)
            return;
        var proxyType = module.Types.Single(type => type.Name == "<RavenMetadataFieldReferences>");
        var replacements = proxies.ToDictionary(pair => pair.Key, pair =>
        {
            var original = pair.Value;
            while (original is SubstitutedFieldSymbol substituted)
                original = substituted.OriginalField;
            var field = module.ImportReference(((PEFieldSymbol)original).GetFieldInfo());
            field.FieldType = NormalizeImportedSignature(module, field.FieldType, original.Type);
            field.DeclaringType = CreateTypeReference(module, pair.Value.ContainingType!, targetReferences);
            return field;
        }, StringComparer.Ordinal);
        RetargetHostTypeScopesFromMetadataMethods(module,
            replacements.Values.Select(field => new MethodReference("", field.FieldType, field.DeclaringType)));
        foreach (var type in EnumerateTypes(module.Types))
            foreach (var method in type.Methods.Where(method => method.HasBody))
                foreach (var instruction in method.Body.Instructions)
                    if (instruction.Operand is FieldReference field && field.DeclaringType.Name == proxyType.Name
                        && replacements.TryGetValue(field.Name, out var replacement))
                        instruction.Operand = replacement;
        module.Types.Remove(proxyType);
    }

    private static void RewriteMetadataMethodProxies(
        ModuleDefinition module,
        IReadOnlyDictionary<string, MetadataMethodProxy>? proxies,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences)
    {
        if (proxies is null || proxies.Count == 0)
            return;

        var proxyType = module.Types.FirstOrDefault(type => type.Name == "<RavenMetadataMethodReferences>");
        var constructorProxyTypes = module.Types.Where(type => type.Name.StartsWith("<RavenMetadataConstructorReference", StringComparison.Ordinal) &&
            proxies.ContainsKey(type.Name)).ToArray();
        if (proxyType is null && constructorProxyTypes.Length == 0)
            throw new InvalidOperationException("Metadata proxy types were not emitted.");

        var replacements = new List<MethodReference>();
        MethodReference Replacement(string key, MethodDefinition context)
        {
            var proxy = proxies[key];
            var reference = CreateMethodReference(module, proxy.Method, targetReferences, new ProxyContext(context, proxy));
            replacements.Add(reference);
            return reference;
        }

        foreach (var type in EnumerateTypes(module.Types))
        {
            foreach (var method in type.Methods)
            {
                for (var index = 0; index < method.Overrides.Count; index++)
                {
                    var declaration = method.Overrides[index];
                    if (declaration.DeclaringType.Name == proxyType?.Name &&
                        proxies.ContainsKey(declaration.Name))
                    {
                        method.Overrides[index] = Replacement(declaration.Name, method);
                    }
                }

                if (!method.HasBody)
                    continue;

                foreach (var instruction in method.Body.Instructions)
                {
                    if (instruction.Operand is MethodReference operand &&
                        (operand.DeclaringType.Name == proxyType?.Name || constructorProxyTypes.Any(type => type.Name == operand.DeclaringType.Name)) &&
                        proxies.ContainsKey(operand.DeclaringType.Name == proxyType?.Name
                            ? operand.Name : operand.DeclaringType.Name))
                    {
                        instruction.Operand = Replacement(operand.DeclaringType.Name == proxyType?.Name
                            ? operand.Name : operand.DeclaringType.Name, method);
                    }
                }
            }
        }

        if (proxyType is not null)
            module.Types.Remove(proxyType);
        foreach (var constructorProxy in constructorProxyTypes)
            module.Types.Remove(constructorProxy);
        // Replacement operands must be present before deciding which scopes are unused.
        RetargetHostTypeScopesFromMetadataMethods(module, replacements);
    }

    private sealed record ProxyContext(MethodDefinition Definition, MetadataMethodProxy Proxy);

    private static MethodReference CreateMethodReference(
        ModuleDefinition module,
        MethodSymbol method,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences, ProxyContext? context = null)
    {
        if (method.OriginalDefinition is PEMethodSymbol definition)
        {
            // Preserve metadata signature modifiers, including init-only setters.
            // A MemberRef on a constructed owner still uses the definition's !n
            // signature; substituting concrete arguments changes the member identity.
            var metadataDefinition = definition.GetMethodBase();
            var imported = module.ImportReference(metadataDefinition);
            // Modified metadata reflection types can import as named value types
            // instead of CLI primitive elements. Preserve wrappers and !n signatures.
            imported.ReturnType = metadataDefinition is System.Reflection.MethodInfo info && info.ReturnType.FullName == "System.Void"
                ? ReplacePrimitiveSignatureElement(imported.ReturnType, module.TypeSystem.Void)
                : NormalizeImportedSignature(module, imported.ReturnType, definition.ReturnType);
            for (var index = 0; index < definition.Parameters.Length; index++)
                imported.Parameters[index].ParameterType = NormalizeImportedSignature(module,
                    imported.Parameters[index].ParameterType, definition.Parameters[index].Type);
            imported.DeclaringType = CreateTypeReference(module, method.ContainingType!, targetReferences, context);
            if (method is not PEMethodSymbol && method.IsGenericMethod)
            {
                var constructed = new GenericInstanceMethod(imported);
                foreach (var argument in method.TypeArguments)
                    constructed.GenericArguments.Add(CreateTypeReference(module, argument, targetReferences, context, asGenericArgument: true));
                return constructed;
            }
            return imported;
        }

        var reference = new MethodReference(
            method.MetadataName,
            method.ReturnType.SpecialType == SpecialType.System_Unit
                ? module.TypeSystem.Void
                : CreateTypeReference(module, method.ReturnType, targetReferences, context),
            CreateTypeReference(module, method.ContainingType!, targetReferences, context))
        {
            HasThis = !method.IsStatic,
            ExplicitThis = false
        };

        foreach (var parameter in method.Parameters)
        {
            var parameterType = CreateTypeReference(module, parameter.Type, targetReferences, context);
            if (parameter.RefKind is RefKind.Ref or RefKind.Out or RefKind.In)
                parameterType = new ByReferenceType(parameterType);
            reference.Parameters.Add(new ParameterDefinition(parameterType));
        }

        return reference;
    }

    internal static TypeReference NormalizeImportedSignature(ModuleDefinition module, TypeReference signature, TypeSymbol type)
    {
        if (signature is GenericParameter)
            return signature;
        if (type is TupleTypeSymbol { UnderlyingTupleType: { } physical })
            type = physical;
        if (type is NullableTypeSymbol annotation && annotation.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType)
            type = annotation.UnderlyingType;
        switch (signature)
        {
            case ArrayType array when type is ArrayTypeSymbol arraySymbol:
                var element = NormalizeImportedSignature(module, array.ElementType, arraySymbol.ElementType);
                if (array.IsVector && arraySymbol is { Rank: 1, IsSZArray: false })
                    return NonVectorArray(element);
                if (ReferenceEquals(element, array.ElementType))
                    return array;
                var result = new ArrayType(element, array.Rank);
                for (int i = 0; i < array.Dimensions.Count; i++)
                    result.Dimensions[i] = array.Dimensions[i];
                return result;
            case ByReferenceType byRef:
                return new ByReferenceType(NormalizeImportedSignature(module, byRef.ElementType,
                    type is RefTypeSymbol reference ? reference.ElementType : type));
            case PointerType pointer when type is PointerTypeSymbol pointerSymbol:
                return new PointerType(NormalizeImportedSignature(module, pointer.ElementType, pointerSymbol.PointedAtType));
            case RequiredModifierType required:
                return new RequiredModifierType(required.ModifierType, NormalizeImportedSignature(module, required.ElementType, type));
            case OptionalModifierType optional:
                return new OptionalModifierType(optional.ModifierType, NormalizeImportedSignature(module, optional.ElementType, type));
            case PinnedType pinned:
                return new PinnedType(NormalizeImportedSignature(module, pinned.ElementType, type));
            case SentinelType sentinel:
                return new SentinelType(NormalizeImportedSignature(module, sentinel.ElementType, type));
        }
        if (signature is GenericInstanceType generic)
        {
            if (type is NullableTypeSymbol nullable && nullable.GetNullableAbiProjection() == NullableAbiProjection.NullableValueType)
                generic.GenericArguments[0] = NormalizeImportedSignature(module, generic.GenericArguments[0], nullable.UnderlyingType);
            else if (type is NamedTypeSymbol named)
            {
                // A nested CLI signature includes the enclosing arguments before the local ones.
                var arguments = named is ConstructedNamedTypeSymbol constructed
                    ? constructed.GetAllTypeArguments()
                    : named.TypeArguments;
                if (arguments.Length == generic.GenericArguments.Count)
                    for (var i = 0; i < arguments.Length; i++)
                        generic.GenericArguments[i] = NormalizeImportedSignature(module, generic.GenericArguments[i], arguments[i]);
            }
            return generic;
        }
        return GetPrimitiveTypeReference(module, type.SpecialType) is { } primitive
            ? ReplacePrimitiveSignatureElement(signature, primitive) : signature;
    }

    private static TypeReference ReplacePrimitiveSignatureElement(TypeReference signature, TypeReference primitive)
        => signature switch
        {
            ByReferenceType byRef => new ByReferenceType(ReplacePrimitiveSignatureElement(byRef.ElementType, primitive)),
            RequiredModifierType required => new RequiredModifierType(required.ModifierType,
                ReplacePrimitiveSignatureElement(required.ElementType, primitive)),
            OptionalModifierType optional => new OptionalModifierType(optional.ModifierType,
                ReplacePrimitiveSignatureElement(optional.ElementType, primitive)),
            PinnedType pinned => new PinnedType(ReplacePrimitiveSignatureElement(pinned.ElementType, primitive)),
            SentinelType sentinel => new SentinelType(ReplacePrimitiveSignatureElement(sentinel.ElementType, primitive)),
            _ => primitive
        };

    private static TypeReference? GetPrimitiveTypeReference(ModuleDefinition module, SpecialType specialType)
    {
        return specialType switch
        {
            SpecialType.System_Void => module.TypeSystem.Void,
            SpecialType.System_Boolean => module.TypeSystem.Boolean,
            SpecialType.System_Char => module.TypeSystem.Char,
            SpecialType.System_SByte => module.TypeSystem.SByte,
            SpecialType.System_Byte => module.TypeSystem.Byte,
            SpecialType.System_Int16 => module.TypeSystem.Int16,
            SpecialType.System_UInt16 => module.TypeSystem.UInt16,
            SpecialType.System_Int32 => module.TypeSystem.Int32,
            SpecialType.System_UInt32 => module.TypeSystem.UInt32,
            SpecialType.System_Int64 => module.TypeSystem.Int64,
            SpecialType.System_UInt64 => module.TypeSystem.UInt64,
            SpecialType.System_Single => module.TypeSystem.Single,
            SpecialType.System_Double => module.TypeSystem.Double,
            SpecialType.System_IntPtr => module.TypeSystem.IntPtr,
            SpecialType.System_UIntPtr => module.TypeSystem.UIntPtr,
            SpecialType.System_String => module.TypeSystem.String,
            SpecialType.System_Object => module.TypeSystem.Object,
            _ => null
        };
    }

    private static TypeReference CreateTypeReference(
        ModuleDefinition module,
        TypeSymbol symbol,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences, ProxyContext? context = null,
        bool asGenericArgument = false)
    {
        if (symbol is TupleTypeSymbol { UnderlyingTupleType: { } tuple })
            return CreateTypeReference(module, tuple, targetReferences, context, asGenericArgument);
        if (symbol is TypeParameterSymbol parameter)
        {
            var methodSlot = parameter.OwnerKind == TypeParameterOwnerKind.Method;
            var ordinal = parameter.Ordinal;
            if (context?.Proxy.Aliases.TryGetValue(RuntimeTypeParameterKey.Create(parameter), out var alias) == true)
            {
                methodSlot = alias.IsMethod;
                ordinal = alias.Ordinal;
            }
            var parameters = methodSlot ? context?.Definition.GenericParameters : context?.Definition.DeclaringType.GenericParameters;
            if (parameters is null || ordinal < 0 || ordinal >= parameters.Count)
                throw new NotSupportedException($"No emitting generic context for '{parameter}' in {context?.Definition.FullName}.");
            return parameters[ordinal];
        }
        if (symbol.SpecialType == SpecialType.System_Unit)
            return module.GetType("System.Unit")
                ?? module.GetTypeReferences().FirstOrDefault(type => type.FullName == "System.Unit")
                ?? throw new InvalidOperationException("The emitted unit value type is missing.");
        if (symbol.SpecialType == SpecialType.System_Void && !asGenericArgument)
            return module.TypeSystem.Void;

        if (symbol is NullableTypeSymbol nullable)
        {
            var underlying = CreateTypeReference(module, nullable.UnderlyingType, targetReferences, context);
            if (nullable.GetNullableAbiProjection() != NullableAbiProjection.NullableValueType)
                return underlying;

            var nullableDefinition = new TypeReference("System", "Nullable`1", module, module.TypeSystem.CoreLibrary)
            {
                IsValueType = true
            };
            var constructedNullable = new GenericInstanceType(nullableDefinition);
            constructedNullable.GenericArguments.Add(underlying);
            return constructedNullable;
        }

        // A nominal Void generic argument is not the CLI no-result signature marker.
        var primitive = asGenericArgument && symbol.SpecialType == SpecialType.System_Void
            ? null
            : GetPrimitiveTypeReference(module, symbol.SpecialType);
        if (primitive is not null)
            return primitive;

        if (symbol is PointerTypeSymbol pointer)
            return new PointerType(pointer.PointedAtType.SpecialType == SpecialType.System_Unit
                ? module.TypeSystem.Void
                : CreateTypeReference(module, pointer.PointedAtType, targetReferences, context));

        if (symbol is ArrayTypeSymbol array)
        {
            var element = CreateTypeReference(module, array.ElementType, targetReferences, context);
            return array is { Rank: 1, IsSZArray: false } ? NonVectorArray(element) : new ArrayType(element, array.Rank);
        }

        if (symbol is ConstructedNamedTypeSymbol constructed &&
            constructed.ConstructedFrom is NamedTypeSymbol definition &&
            !SymbolEqualityComparer.Default.Equals(constructed, definition))
        {
            var generic = new GenericInstanceType(CreateTypeReference(module, definition, targetReferences, context));
            // A CLI nested type carries its enclosing generic arguments before its own.
            foreach (var argument in constructed.GetAllTypeArguments())
                generic.GenericArguments.Add(CreateTypeReference(module, argument, targetReferences, context, asGenericArgument: true));
            return generic;
        }

        if (symbol is not NamedTypeSymbol named)
            throw new NotSupportedException($"Metadata emission does not yet support type '{symbol}'.");

        IMetadataScope scope = module;
        if (named.ContainingAssembly is { } assembly &&
            !(assembly is SourceAssemblySymbol && assembly.Name == module.Assembly.Name.Name))
        {
            if (targetReferences is null || !targetReferences.TryGetValue(assembly.Name, out var targetReference))
                targetReference = new AssemblyNameReference(assembly.Name, new Version(0, 0, 0, 0));

            var existing = module.AssemblyReferences.FirstOrDefault(candidate =>
                string.Equals(candidate.Name, targetReference.Name, StringComparison.OrdinalIgnoreCase));
            if (existing is null)
            {
                existing = CloneAssemblyReference(targetReference);
                module.AssemblyReferences.Add(existing);
            }

            scope = existing;
        }

        var metadataContainingType = named is UnionCaseTypeSymbol { IsUnionCase: true } unionCase
            ? unionCase.MetadataContainingType
            : named.ContainingType;
        if (metadataContainingType is { } containingType)
        {
            return new TypeReference(string.Empty, named.MetadataName, module, scope)
            {
                DeclaringType = CreateTypeReference(module, containingType, targetReferences, context),
                IsValueType = named.IsValueType
            };
        }

        var fullMetadataName = named.ToFullyQualifiedMetadataName();
        var namespaceSeparator = fullMetadataName.LastIndexOf('.');
        var namespaceName = namespaceSeparator >= 0
            ? fullMetadataName[..namespaceSeparator]
            : string.Empty;
        var typeName = namespaceSeparator >= 0
            ? fullMetadataName[(namespaceSeparator + 1)..]
            : fullMetadataName;

        return new TypeReference(namespaceName, typeName, module, scope)
        {
            IsValueType = named.IsValueType
        };
    }

    private static void RetargetHostTypeScopesFromMetadataMethods(
        ModuleDefinition module,
        IEnumerable<MethodReference> methods)
    {
        var targetScopes = new Dictionary<string, AssemblyNameReference>(StringComparer.Ordinal);
        foreach (var method in methods)
        {
            if (method is GenericInstanceMethod generic)
                foreach (var argument in generic.GenericArguments) AddTargetTypeScope(argument, targetScopes);
            AddTargetTypeScope(method.DeclaringType, targetScopes);
            AddTargetTypeScope(method.ReturnType, targetScopes);
            foreach (var parameter in method.Parameters)
                AddTargetTypeScope(parameter.ParameterType, targetScopes);
        }

        if (targetScopes.Count == 0)
            return;

        var replacedScopes = new HashSet<AssemblyNameReference>();
        foreach (var typeReference in EnumerateTypeReferences(module))
        {
            var innermost = GetInnermostTypeReference(typeReference);
            if (!targetScopes.TryGetValue(innermost.FullName, out var targetScope) ||
                innermost.Scope is not AssemblyNameReference currentScope ||
                ReferenceEquals(currentScope, targetScope))
            {
                continue;
            }

            innermost.Scope = targetScope;
            replacedScopes.Add(currentScope);
        }

        foreach (var replacedScope in replacedScopes)
        {
            if (!ModuleStillUsesReference(module, replacedScope))
                module.AssemblyReferences.Remove(replacedScope);
        }
    }

    private static bool RetargetRuntimeTypesToDeclaredScopes(
        ModuleDefinition module,
        Func<string, AssemblyNameReference?>? resolveTargetTypeScope)
    {
        if (resolveTargetTypeScope is null)
            return false;

        var replacedScopes = new HashSet<AssemblyNameReference>();
        foreach (var type in EnumerateTypeReferences(module))
        {
            var definition = GetInnermostTypeReference(type);
            if (definition.Scope is not AssemblyNameReference currentScope ||
                (currentScope.Name != "System.Runtime" &&
                 !currentScope.Name.StartsWith("System.Private.", StringComparison.Ordinal)))
                continue;

            // Host implementation types can live behind target reference facades,
            // including XML as well as core-library types. Use the selected semantic
            // declaration rather than leaking a private runtime assembly into metadata.
            var target = resolveTargetTypeScope(definition.FullName.Replace('/', '+'));
            if (target is null || target.FullName == currentScope.FullName)
                continue;

            var scope = module.AssemblyReferences.FirstOrDefault(reference => reference.FullName == target.FullName);
            if (scope is null)
            {
                scope = CloneAssemblyReference(target);
                module.AssemblyReferences.Add(scope);
            }
            definition.Scope = scope;
            replacedScopes.Add(currentScope);
        }

        foreach (var scope in replacedScopes)
            if (!ModuleStillUsesReference(module, scope))
                module.AssemblyReferences.Remove(scope);

        return replacedScopes.Count > 0;
    }

    private static void RetargetKeptCoreLibraryTypeScopes(
        ModuleDefinition module,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences)
    {
        if (targetReferences is null ||
            !targetReferences.TryGetValue("System.Private.CoreLib", out var targetCoreLibrary))
        {
            return;
        }

        var runtimeReferences = module.AssemblyReferences
            .Where(reference => string.Equals(reference.Name, "System.Runtime", StringComparison.OrdinalIgnoreCase))
            .ToArray();
        if (runtimeReferences.Length == 0)
            return;

        var coreLibraryReference = module.AssemblyReferences.FirstOrDefault(reference =>
            string.Equals(reference.Name, targetCoreLibrary.Name, StringComparison.OrdinalIgnoreCase));
        if (coreLibraryReference is null)
        {
            coreLibraryReference = CloneAssemblyReference(targetCoreLibrary);
            module.AssemblyReferences.Add(coreLibraryReference);
        }

        foreach (var runtimeReference in runtimeReferences)
        {
            foreach (var typeReference in EnumerateTypeReferences(module))
                RetargetKeptCoreLibraryTypeScope(typeReference, runtimeReference, coreLibraryReference);

            foreach (var memberReference in EnumerateMemberReferences(module))
            {
                if (memberReference.DeclaringType is { } declaringType)
                    RetargetKeptCoreLibraryTypeScope(declaringType, runtimeReference, coreLibraryReference);
            }
        }
    }

    private static void RetargetKeptCoreLibraryTypeScope(
        TypeReference typeReference,
        AssemblyNameReference runtimeReference,
        AssemblyNameReference coreLibraryReference)
    {
        var innermost = GetInnermostTypeReference(typeReference);
        if (ReferenceEquals(innermost.Scope, runtimeReference) &&
            ShouldKeepCoreLibScope(innermost.FullName, innermost.Namespace ?? string.Empty))
        {
            innermost.Scope = coreLibraryReference;
        }
    }

    private static void AddTargetTypeScope(
        TypeReference typeReference,
        IDictionary<string, AssemblyNameReference> targetScopes)
    {
        var innermost = GetInnermostTypeReference(typeReference);
        if (innermost.Scope is AssemblyNameReference scope)
            targetScopes.TryAdd(innermost.FullName, scope);

        if (typeReference is GenericInstanceType generic)
        {
            foreach (var argument in generic.GenericArguments)
                AddTargetTypeScope(argument, targetScopes);
        }
        else if (typeReference is TypeSpecification specification &&
                 !ReferenceEquals(specification.ElementType, typeReference))
        {
            AddTargetTypeScope(specification.ElementType, targetScopes);
        }
    }

    private static bool RestoreEnumBackingFieldFlags(ModuleDefinition module)
    {
        // PersistedAssemblyBuilder masks reserved field flags, including the
        // RTSpecialName bit required by ECMA-335 II.14.3 for enum value__ fields.
        var changed = false;
        foreach (var type in module.GetTypes().Where(type => type.IsEnum))
        {
            foreach (var field in type.Fields.Where(field => !field.IsStatic && field.Name == "value__"))
            {
                var required = FieldAttributes.SpecialName | FieldAttributes.RTSpecialName;
                if ((field.Attributes & required) == required)
                    continue;
                field.Attributes |= required;
                changed = true;
            }
        }
        return changed;
    }

    private static IEnumerable<TypeDefinition> EnumerateTypes(IEnumerable<TypeDefinition> types)
    {
        foreach (var type in types)
        {
            yield return type;
            foreach (var nested in EnumerateTypes(type.NestedTypes))
                yield return nested;
        }
    }

    private static void RetargetAssemblyIdentities(
        ModuleDefinition module,
        IReadOnlyDictionary<string, AssemblyNameReference>? targetReferences)
    {
        if (targetReferences is null || targetReferences.Count == 0)
            return;

        foreach (var reference in module.AssemblyReferences)
        {
            if (!targetReferences.TryGetValue(reference.Name, out var targetReference))
                continue;

            reference.Version = targetReference.Version;
            reference.Culture = targetReference.Culture;
            reference.IsRetargetable = targetReference.IsRetargetable;
            reference.IsWindowsRuntime = targetReference.IsWindowsRuntime;
            reference.HasPublicKey = targetReference.HasPublicKey;
            // Cecil uses null to clear a key/token; its legacy metadata does not
            // express nullable setters. These assignments intentionally clear state.
            if (targetReference.HasPublicKey)
            {
                reference.PublicKey = [.. targetReference.PublicKey];
                reference.PublicKeyToken = null;
            }
            else
            {
                reference.PublicKey = null;
                reference.PublicKeyToken = targetReference.PublicKeyToken is { Length: > 0 } token
                    ? [.. token]
                    : null;
            }
        }
    }

    private static void ConfigureSymbols(
        ReaderParameters readerParameters,
        Stream? pdbInput,
        Stream? pdbOutput)
    {
        if (pdbInput is null || pdbOutput is null)
            return;

        pdbInput.Position = 0;
        readerParameters.ReadSymbols = true;
        readerParameters.SymbolReaderProvider = new PortablePdbReaderProvider();
        readerParameters.SymbolStream = pdbInput;
    }

    private static WriterParameters CreateWriterParameters(Stream? pdbOutput)
        => pdbOutput is null
            ? new WriterParameters()
            : new WriterParameters
            {
                WriteSymbols = true,
                SymbolWriterProvider = pdbOutput is FileStream file && !string.IsNullOrWhiteSpace(file.Name)
                    ? new PdbFileWriterProvider(Path.GetFileName(file.Name))
                    : new PortablePdbWriterProvider(),
                SymbolStream = pdbOutput
            };

    private static void CopySymbols(Stream? pdbInput, Stream? pdbOutput)
    {
        if (pdbInput is null || pdbOutput is null)
            return;

        pdbInput.Position = 0;
        pdbInput.CopyTo(pdbOutput);
    }

    private static AssemblyNameReference CloneAssemblyReference(AssemblyNameReference source)
    {
        var clone = new AssemblyNameReference(source.Name, source.Version)
        {
            Culture = source.Culture,
            HasPublicKey = source.HasPublicKey,
            IsRetargetable = source.IsRetargetable,
            IsWindowsRuntime = source.IsWindowsRuntime
        };

        if (source.HasPublicKey)
            clone.PublicKey = [.. source.PublicKey];
        else
            clone.PublicKeyToken = [.. source.PublicKeyToken];

        return clone;
    }

    private static AssemblyNameReference CreateSystemRuntimeReference(AssemblyNameReference sourceReference)
    {
        var runtimeReference = new AssemblyNameReference("System.Runtime", sourceReference.Version)
        {
            Culture = sourceReference.Culture,
            HasPublicKey = false
        };

        runtimeReference.PublicKeyToken = [.. SystemRuntimePublicKeyToken];
        return runtimeReference;
    }

    private static void RewriteReferenceScope(
        ModuleDefinition module,
        AssemblyNameReference oldReference,
        AssemblyNameReference newReference,
        bool rewriteAll = false)
    {
        foreach (var typeReference in EnumerateTypeReferences(module))
        {
            RewriteTypeReferenceScope(typeReference, oldReference, newReference, rewriteAll);
        }
    }

    private static void RewriteTypeReferenceScope(
        TypeReference typeReference,
        AssemblyNameReference oldReference,
        AssemblyNameReference newReference,
        bool rewriteAll)
    {
        var innermost = GetInnermostTypeReference(typeReference);
        if (ReferenceEquals(innermost.Scope, oldReference) &&
            (rewriteAll || ShouldRewriteToSystemRuntime(typeReference)))
        {
            innermost.Scope = newReference;
        }
    }

    private static bool ShouldRewriteToSystemRuntime(TypeReference typeReference)
    {
        var innermost = GetInnermostTypeReference(typeReference);
        return !ShouldKeepCoreLibScope(innermost.FullName, innermost.Namespace ?? string.Empty);
    }

    private static bool ShouldKeepCoreLibScope(string fullName, string namespaceName)
    {
        if (KeepCoreLibTypeNames.Contains(fullName))
            return true;

        foreach (var prefix in KeepCoreLibNamespacePrefixes)
        {
            if (namespaceName.StartsWith(prefix, StringComparison.Ordinal) ||
                fullName.StartsWith(prefix + ".", StringComparison.Ordinal))
                return true;
        }

        return false;
    }

    private static TypeReference GetInnermostTypeReference(TypeReference typeReference)
    {
        var current = typeReference;
        while (current is TypeSpecification specification)
            current = specification.ElementType;

        return current;
    }

    private static IEnumerable<MemberReference> EnumerateMemberReferences(ModuleDefinition module)
    {
        foreach (var member in module.GetMemberReferences())
            yield return member;

        // Rewritten references are not necessarily in Cecil's original metadata table.
        foreach (var method in module.GetTypes().SelectMany(type => type.Methods))
        {
            foreach (var declaration in method.Overrides)
                yield return declaration;

            if (!method.HasBody)
                continue;

            foreach (var instruction in method.Body.Instructions)
            {
                if (instruction.Operand is MemberReference member)
                    yield return member;
            }
        }
    }

    private static IEnumerable<TypeReference> EnumerateTypeReferences(ModuleDefinition module)
    {
        foreach (var type in module.GetTypeReferences())
            foreach (var nested in EnumerateSignatureTypes(type))
                yield return nested;

        // Proxy replacements are new references, absent from the original metadata tables.
        foreach (var member in EnumerateMemberReferences(module))
        {
            if (member.DeclaringType is { } owner)
                foreach (var type in EnumerateSignatureTypes(owner))
                    yield return type;
            if (member is MethodReference method)
            {
                foreach (var type in EnumerateSignatureTypes(method.ReturnType))
                    yield return type;
                foreach (var parameter in method.Parameters)
                    foreach (var type in EnumerateSignatureTypes(parameter.ParameterType))
                        yield return type;
                if (method is GenericInstanceMethod generic)
                    foreach (var argument in generic.GenericArguments)
                        foreach (var type in EnumerateSignatureTypes(argument))
                            yield return type;
            }
            else if (member is FieldReference field)
            {
                foreach (var type in EnumerateSignatureTypes(field.FieldType))
                    yield return type;
            }
        }
    }

    private static IEnumerable<TypeReference> EnumerateSignatureTypes(TypeReference type)
    {
        // Cecil derives a generic parameter’s scope from its declaring type or method.
        if (type is GenericParameter)
            yield break;
        if (type is FunctionPointerType pointer)
        {
            foreach (var nested in EnumerateSignatureTypes(pointer.ReturnType))
                yield return nested;
            foreach (var parameter in pointer.Parameters)
                foreach (var nested in EnumerateSignatureTypes(parameter.ParameterType))
                    yield return nested;
            yield break;
        }
        if (type is GenericInstanceType generic)
            foreach (var argument in generic.GenericArguments)
                foreach (var nested in EnumerateSignatureTypes(argument))
                    yield return nested;
        if (type is IModifierType modifier)
            foreach (var nested in EnumerateSignatureTypes(modifier.ModifierType))
                yield return nested;
        if (type is TypeSpecification specification)
        {
            foreach (var nested in EnumerateSignatureTypes(specification.ElementType))
                yield return nested;
        }
        else
        {
            yield return type;
        }
    }

    private static bool ModuleStillUsesReference(ModuleDefinition module, AssemblyNameReference reference)
    {
        foreach (var typeReference in EnumerateTypeReferences(module))
        {
            if (ReferenceEquals(GetInnermostTypeReference(typeReference).Scope, reference))
                return true;
        }

        return false;
    }
}
