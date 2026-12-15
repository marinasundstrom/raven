using System.Collections.Immutable;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// Logical source ownership/categories. Physical CLI carrier types are adapter policy.
internal enum EmissionDeclarationKind { AsyncMethod, AsyncStateMachine, ObjectRoot, ObjectRootSlot, StaticInterfaceMethodBody, StaticInterfaceMethod, Enum, AssemblyFunction, NamespacedAssemblyFunction, StaticMethod, StaticType, RootClass, ValueType, ValueTypeAncestry, PositionalRecordStorage, PositionalReferenceRecordStorage, NestedType, InstanceMethod, Constructor, InitAccessor, PropertyAccessor, IndexerAccessor, Interface, InterfaceMethod, InterfaceProperty, InterfaceIndexer, InterfaceInheritance, InterfaceImplementation, ValueInterfaceImplementation, ValueObjectOverride, ReferenceObjectOverride }

// Admission for the bounded shared plan, not a description of an entire runtime.
// Each adapter explicitly opts into supported logical operations and built-in types.
// This contains neither CLI opcodes nor backend metadata handles.
internal sealed class EmissionCapabilities(
    IEnumerable<EmissionPrimitiveType> types, IEnumerable<LinearInstructionKind> instructions,
    IEnumerable<EmissionDeclarationKind>? declarations = null,
    IEnumerable<Accessibility>? typeVisibilities = null,
    IEnumerable<Accessibility>? methodVisibilities = null,
    IEnumerable<Accessibility>? functionVisibilities = null,
    bool allowsRootClassLocals = false, bool allowsRootClassSignatures = false, bool allowsArrays = false, bool allowsGenericMethods = false, bool allowsGenericInstanceMethods = false, bool allowsGenericInterfaceMethods = false, bool allowsGenericStaticOwners = false, bool allowsGenericClassOwners = false, bool allowsConstructedFieldReferences = false, bool allowsNominalTypeBounds = false, bool allowsSpecialTypeConstraints = false, bool allowsGenericInterfaceDeclarations = false, bool allowsInterfaceSignatures = false, bool allowsInterfaceDispatch = false, bool allowsExternalReferenceSignatures = false, bool allowsExternalValueSignatures = false, bool allowsExternalInstanceCalls = false, bool allowsManagedReferences = false, bool allowsExternalValueInstanceCalls = false, bool allowsExternalConstructors = false, bool allowsNestedExternalTypes = false, bool allowsFunctionValues = false, bool allowsImportedFunctionValues = false, bool allowsLoweredExtensionCalls = false, bool allowsCasePatterns = false, bool allowsReferenceEnumeration = false, bool allowsConstructedInterfaceInheritance = false, bool allowsConstructedInterfaceImplementations = false, bool allowsExternalInterfaceDeclarations = false, bool allowsObjectDisplayDispatch = false, bool allowsObjectHashDispatch = false, bool allowsRangeEnumeration = false, bool allowsMethodInterfaceBounds = false, bool allowsClassVirtualSlots = false, bool allowsLocalClassInheritance = false, bool allowsClosedClassFamilies = false, bool allowsProtectedConstructors = false, bool allowsClosedInterfaceFamilies = false, bool allowsParameterArrays = false, bool allowsUnmanagedPointers = false, bool allowsGenericPointerTargets = false, bool allowsValuePointerTargets = false, bool allowsGenericObjectRootBase = false, bool allowsCustomAttributes = false, bool allowsExternalFieldlessClassInheritance = false, bool allowsInternalExternalSymbols = false, bool allowsExternalClassInheritance = false, bool allowsGenericFunctionCaptures = false, bool allowsStaticFields = false, bool allowsImportedCompositionCalls = false, bool allowsInterfaceVariance = false, bool allowsGenericLocalClassInheritance = false, bool allowsConstructedClassBases = false, bool allowsGenericExternalClassInheritance = false, bool allowsGenericClassVirtualSlots = false, bool allowsAbstractGenericClasses = false, bool allowsFunctionReturnProjection = false, bool allowsFunctionTypeConstraints = false, bool allowsMethodFunctionTypeConstraints = false, bool allowsMethodCategoryConstraints = false, bool allowsMethodClassBounds = false, bool allowsDecimalValueContracts = false, bool allowsParameterDefaults = false, Func<NamedTypeSymbol, bool>? allowsRefLikeType = null, Func<NamedTypeSymbol, bool>? allowsValueCapture = null, Func<NamedTypeSymbol, bool>? allowsDefaultEmptyCollection = null, bool allowsArrayReferenceEquality = false,
    bool requiresBaseBeforeFieldStores = false)
{
    internal bool RequiresBaseBeforeFieldStores { get; } = requiresBaseBeforeFieldStores;
    internal bool AllowsArrayReferenceEquality { get; } = allowsArrayReferenceEquality;
    internal bool AllowsGenericInterfaceMethods { get; } = allowsGenericInterfaceMethods;
    internal bool AllowsAbstractGenericClasses { get; } = allowsAbstractGenericClasses;
    internal bool AllowsGenericClassVirtualSlots { get; } = allowsGenericClassVirtualSlots;
    internal bool AllowsGenericExternalClassInheritance { get; } = allowsGenericExternalClassInheritance;
    internal bool AllowsConstructedClassBases { get; } = allowsConstructedClassBases;
    internal bool AllowsGenericLocalClassInheritance { get; } = allowsGenericLocalClassInheritance;
    internal bool AllowsInterfaceVariance { get; } = allowsInterfaceVariance;
    internal bool AllowsImportedCompositionCalls { get; } = allowsImportedCompositionCalls;
    internal bool AllowsStaticFields { get; } = allowsStaticFields;
    // Shape admission only; semantic binding and backend import enforce friend access.
    internal bool AllowsInternalExternalSymbols { get; } = allowsInternalExternalSymbols;
    internal bool AllowsGenericObjectRootBase { get; } = allowsGenericObjectRootBase;
    internal bool AllowsUnmanagedPointers { get; } = allowsUnmanagedPointers;
    internal bool AllowsValuePointerTargets { get; } = allowsValuePointerTargets;
    internal bool AllowsGenericPointerTargets { get; } = allowsGenericPointerTargets;
    internal bool AllowsParameterArrays { get; } = allowsParameterArrays;
    internal bool AllowsParameterDefaults { get; } = allowsParameterDefaults;
    internal bool AllowsClosedInterfaceFamilies { get; } = allowsClosedInterfaceFamilies;
    internal bool AllowsClosedClassFamilies { get; } = allowsClosedClassFamilies;
    internal bool AllowsProtectedConstructors { get; } = allowsProtectedConstructors;
    internal bool AllowsClassVirtualSlots { get; } = allowsClassVirtualSlots;
    internal bool AllowsCustomAttributes { get; } = allowsCustomAttributes;
    internal bool AllowsExternalClassInheritance { get; } = allowsExternalClassInheritance;
    internal bool AllowsExternalFieldlessClassInheritance { get; } = allowsExternalFieldlessClassInheritance;
    internal bool AllowsLocalClassInheritance { get; } = allowsLocalClassInheritance;
    internal bool AllowsMethodInterfaceBounds { get; } = allowsMethodInterfaceBounds;

    private readonly ImmutableHashSet<EmissionPrimitiveType> types = types.ToImmutableHashSet();
    private readonly ImmutableHashSet<LinearInstructionKind> instructions = instructions.ToImmutableHashSet();

    private readonly ImmutableHashSet<EmissionDeclarationKind> declarations = (declarations ?? []).ToImmutableHashSet();

    private readonly ImmutableHashSet<Accessibility> typeVisibilities = (typeVisibilities ?? []).ToImmutableHashSet();

    private readonly ImmutableHashSet<Accessibility> methodVisibilities = (methodVisibilities ?? []).ToImmutableHashSet();

    private readonly ImmutableHashSet<Accessibility> functionVisibilities = (functionVisibilities ?? []).ToImmutableHashSet();

    internal bool AllowsRangeEnumeration { get; } = allowsRangeEnumeration;
    internal bool AllowsObjectHashDispatch { get; } = allowsObjectHashDispatch;
    internal bool AllowsObjectDisplayDispatch { get; } = allowsObjectDisplayDispatch;
    internal bool AllowsExternalInterfaceDeclarations { get; } = allowsExternalInterfaceDeclarations;
    internal bool AllowsConstructedInterfaceInheritance { get; } = allowsConstructedInterfaceInheritance;
    internal bool AllowsConstructedInterfaceImplementations { get; } = allowsConstructedInterfaceImplementations;
    internal bool AllowsReferenceEnumeration { get; } = allowsReferenceEnumeration;
    internal bool AllowsCasePatterns { get; } = allowsCasePatterns;
    internal bool AllowsLoweredExtensionCalls { get; } = allowsLoweredExtensionCalls;
    internal bool AllowsGenericFunctionCaptures { get; } = allowsGenericFunctionCaptures;
    internal bool AllowsFunctionValues { get; } = allowsFunctionValues;
    internal bool AllowsImportedFunctionValues { get; } = allowsImportedFunctionValues;
    internal bool AllowsExternalConstructors { get; } = allowsExternalConstructors;
    internal bool AllowsNestedExternalTypes { get; } = allowsNestedExternalTypes;
    internal bool AllowsDecimalValueContracts { get; } = allowsDecimalValueContracts;
    internal bool AllowsExternalValueInstanceCalls { get; } = allowsExternalValueInstanceCalls;
    internal bool AllowsManagedReferences { get; } = allowsManagedReferences;
    internal bool AllowsExternalInstanceCalls { get; } = allowsExternalInstanceCalls;
    internal bool AllowsExternalValueSignatures { get; } = allowsExternalValueSignatures;
    internal bool AllowsExternalReferenceSignatures { get; } = allowsExternalReferenceSignatures;
    internal bool AllowsInterfaceDispatch { get; } = allowsInterfaceDispatch;
    internal bool AllowsInterfaceSignatures { get; } = allowsInterfaceSignatures;
    internal bool AllowsGenericInterfaceDeclarations { get; } = allowsGenericInterfaceDeclarations;
    internal bool AllowsSpecialTypeConstraints { get; } = allowsSpecialTypeConstraints;
    internal bool AllowsValueCapture(NamedTypeSymbol type) => type.IsValueType && !type.IsRefLikeType && allowsValueCapture?.Invoke(type) == true;

    internal bool AllowsDefaultEmptyCollection(NamedTypeSymbol type) => allowsDefaultEmptyCollection?.Invoke(type) == true;

    internal bool AllowsRefLikeType(NamedTypeSymbol type) => allowsRefLikeType?.Invoke(type) == true;

    internal bool AllowsMethodClassBounds { get; } = allowsMethodClassBounds;
    internal bool AllowsMethodCategoryConstraints { get; } = allowsMethodCategoryConstraints;
    internal bool AllowsMethodFunctionTypeConstraints { get; } = allowsMethodFunctionTypeConstraints;
    internal bool AllowsFunctionReturnProjection { get; } = allowsFunctionReturnProjection;
    internal bool AllowsFunctionTypeConstraints { get; } = allowsFunctionTypeConstraints;
    internal bool AllowsNominalTypeBounds { get; } = allowsNominalTypeBounds;
    internal bool AllowsGenericClassOwners { get; } = allowsGenericClassOwners;
    internal bool AllowsConstructedFieldReferences { get; } = allowsConstructedFieldReferences;
    internal bool AllowsGenericStaticOwners { get; } = allowsGenericStaticOwners;

    internal bool AllowsGenericInstanceMethods { get; } = allowsGenericInstanceMethods;

    internal bool AllowsGenericMethods { get; } = allowsGenericMethods;

    internal bool AllowsArrays { get; } = allowsArrays;

    internal bool AllowsRootClassSignatures { get; } = allowsRootClassSignatures;

    internal bool AllowsRootClassLocals { get; } = allowsRootClassLocals;

    internal bool AllowsFunctionVisibility(Accessibility visibility) => functionVisibilities.Contains(visibility);
    internal bool AllowsMethodVisibility(Accessibility visibility) => methodVisibilities.Contains(visibility);
    internal bool AllowsTypeVisibility(Accessibility visibility) => typeVisibilities.Contains(visibility);
    internal bool Allows(EmissionDeclarationKind declaration) => declarations.Contains(declaration);
    internal bool Allows(EmissionPrimitiveType type) => types.Contains(type);
    internal bool Allows(LinearInstructionKind instruction) => instructions.Contains(instruction);
    internal bool Allows(EmissionType type)
    {
        if (type.Nominal is TupleTypeSymbol tuple && Allows(LinearInstructionKind.NewTuple))
            return !type.IsByReference && tuple.TupleElements.All(e => CallableSignature.TryType(e.Type, false, out var element, this) && Allows(element));
        if (type.FunctionReturn is not null) return AllowsFunctionReturnProjection;
        if (type.Composition is not null) return AllowsImportedCompositionCalls && (!type.IsByReference || AllowsManagedReferences);
        if (type.IsByReference) return AllowsManagedReferences && Allows(type with { IsByReference = false });
        if (type.Pointer is { } pointer) return AllowsUnmanagedPointers && CallableSignature.IsSupportedPointer(pointer, allowGenericTargets: AllowsGenericPointerTargets, allowValueTargets: AllowsValuePointerTargets);
        if (type.Nominal is { TypeKind: TypeKind.Delegate } function)
            return AllowsFunctionValues && CallableSignature.TryFunction(function, out var shape, this) && Allows(shape);
        if (type.Nominal is NamedTypeSymbol { TypeKind: TypeKind.Enum, EnumUnderlyingType.SpecialType: SpecialType.System_Int32 }) return Allows(EmissionDeclarationKind.Enum);
        if (type.Nominal is { } externalValue && AllowsExternalValueSignatures && CallableSignature.IsExternalValue(externalValue, AllowsNestedExternalTypes, AllowsInternalExternalSymbols))
            return externalValue.Arity == 0 || AllowsGenericClassOwners && externalValue.TypeArguments.All(t => CallableSignature.TryType(t, false, out var argument, this) && Allows(argument));
        if (type.Nominal is { } external && AllowsExternalReferenceSignatures && CallableSignature.IsExternalReference(external, AllowsNestedExternalTypes, AllowsInternalExternalSymbols))
            return (external.TypeKind == TypeKind.Interface ? AllowsInterfaceSignatures : AllowsRootClassSignatures) &&
                (external.Arity == 0 || AllowsGenericClassOwners && external.TypeArguments.All(t => CallableSignature.TryType(t, false, out var argument, this) && Allows(argument)));
        if (type.Primitive is { } primitive) return Allows(primitive);
        if (type.Array is { } array)
            return AllowsArrays && CallableSignature.TryType(array.ElementType, false, out var element, this) && Allows(element);
        if (type.OwnerParameter is { } parameter)
        {
            var parameterOwner = parameter.DeclaringTypeParameterOwner!;
            return parameterOwner.TypeKind == TypeKind.Interface ? AllowsGenericInterfaceDeclarations
                : parameterOwner.IsStatic ? AllowsGenericStaticOwners : AllowsGenericClassOwners;
        }
        if (type.MethodParameter is not null) return AllowsGenericMethods;
        if (type.Nominal is { TypeKind: TypeKind.Interface } contract)
            return AllowsInterfaceSignatures && SourceInterfacePlan.HasSupportedIdentity(contract, this) &&
                (contract.Arity == 0 || AllowsGenericInterfaceDeclarations && contract.TypeArguments.All(t =>
                    CallableSignature.TryType(t, false, out var argument, this) && Allows(argument)));
        if (type.Nominal is not { } owner || !AllowsRootClassSignatures) return false;
        return SourceTypePlan.TryCreate(owner, out _, this) && (owner.Arity == 0 || AllowsGenericClassOwners && owner.TypeArguments.All(t =>
            CallableSignature.TryType(t, false, out var argument, this) && Allows(argument)));
    }
    internal bool Allows(CallableSignature signature) => (!signature.HasSpecialTypeConstraints || AllowsSpecialTypeConstraints) && (!signature.HasTypeBounds || AllowsNominalTypeBounds) && (signature.DeclaringTypeArity == 0 || (signature.DeclaringTypeIsStatic ? AllowsGenericStaticOwners : AllowsGenericClassOwners)) && (signature.GenericParameterNames.IsDefaultOrEmpty || AllowsGenericMethods && (!signature.IsInstance || AllowsGenericInstanceMethods)) && Allows(signature.ReturnType) && signature.ParameterTypes.All(Allows);
    internal bool Allows(PrimitiveCallableSignature signature)
        => Allows(signature.ReturnType) && signature.ParameterTypes.All(Allows);
}
