using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal class TypeGenerator
{
    readonly Dictionary<MethodSymbol, MethodGenerator> _methodGenerators = new Dictionary<MethodSymbol, MethodGenerator>(SymbolEqualityComparer.Default);
    readonly Dictionary<FieldSymbol, FieldBuilder> _fieldBuilders = new Dictionary<FieldSymbol, FieldBuilder>(SymbolEqualityComparer.Default);
    private ClosureRegistry? _closures;

    internal ClosureRegistry Closures => _closures ??= new ClosureRegistry(this);

    private Dictionary<MethodSymbol, MethodBuilder>? _baseCallBridges;
    private HashSet<MethodSymbol>? _inheritedInterfaceSlots;
    private List<InterfaceForwarder>? _importedInterfaceForwarders;
    private int _lambdaClosureOrdinal;

    private Compilation _compilation;
    private ExtensionGroupEmission? _extensionGroup;

    public CodeGenerator CodeGen { get; }
    public Compilation Compilation => _compilation ??= CodeGen.Compilation;
    public TypeSymbol TypeSymbol { get; }
    public TypeBuilder? TypeBuilder { get; private set; }

    public IEnumerable<MethodGenerator> MethodGenerators => _methodGenerators.Values;

    public Type? Type { get; private set; }

    ImmutableArray<TypeParameterSymbol> _inheritedTypeParameters = ImmutableArray<TypeParameterSymbol>.Empty;
    bool _releasedInheritedTypeParameters;
    bool _memberBuildersDefined;

    public TypeGenerator(CodeGenerator codeGen, TypeSymbol typeSymbol)
    {
        CodeGen = codeGen;
        TypeSymbol = typeSymbol;
    }

    public void DefineTypeBuilder()
    {
        TypeAttributes typeAttributes = TypeAttributes.Public;
        var hoistNestedSealedHierarchyCase = TypeSymbol is NamedTypeSymbol candidate && TypeMetadataEmission.ShouldHoist(candidate);

        if (TypeSymbol is NamedTypeSymbol named)
        {
            if (named is SourceNamedTypeSymbol sourceNamed && sourceNamed.IsExtensionDeclaration)
            {
                TypeBuilder = ExtensionGroupEmission.DefineContainer(this, sourceNamed);
                TypeAttributeEmission.ApplyCommon(this, TypeBuilder);
                TypeAttributeEmission.ApplyClosure(this, TypeBuilder);
                _extensionGroup = ExtensionGroupEmission.Define(this, TypeBuilder, sourceNamed);
                return;
            }

            if (named.TypeKind == TypeKind.Delegate)
            {
                var accessibilityAttributes = TypeMetadataEmission.Visibility(named);
                var delegateAttributes = accessibilityAttributes |
                    TypeAttributes.Class |
                    TypeAttributes.Sealed |
                    TypeAttributes.AutoClass |
                    TypeAttributes.AnsiClass;

                if (named.ContainingType is NamedTypeSymbol delegateContainingType)
                {
                    var containingGenerator = CodeGen.GetOrCreateTypeGenerator(delegateContainingType);
                    if (containingGenerator.TypeBuilder is null)
                        containingGenerator.DefineTypeBuilder();

                    TypeBuilder = containingGenerator.TypeBuilder!.DefineNestedType(
                        TypeMetadataEmission.NestedName(named),
                        delegateAttributes,
                        ResolveClrType(named.BaseType));
                }
                else
                {
                    TypeBuilder = CodeGen.ModuleBuilder.DefineType(
                        named.ToFullyQualifiedMetadataName(),
                        delegateAttributes,
                        ResolveClrType(named.BaseType));
                }

                DefineTypeGenericParameters(named);
                TypeAttributeEmission.ApplyCommon(this, TypeBuilder);
                return;
            }

            if (named.TypeKind == TypeKind.Interface)
            {
                typeAttributes = TypeMetadataEmission.Visibility(named) | TypeAttributes.Interface | TypeAttributes.Abstract;
            }
            else
            {
                typeAttributes = TypeMetadataEmission.Visibility(named);
                if (named.TypeKind == TypeKind.Struct)
                {
                    typeAttributes |= TypeAttributes.Class | TypeAttributes.Sealed | TypeAttributes.SequentialLayout | TypeAttributes.AnsiClass;
                }
                else
                {
                    if (named.IsAbstract)
                        typeAttributes |= TypeAttributes.Abstract;

                    if (named is SourceNamedTypeSymbol sn && sn.IsSealedHierarchy)
                    {
                        // Sealed hierarchy: do NOT emit IL sealed — inheritance is allowed for permitted types
                    }
                    else if (named.IsClosed)
                    {
                        typeAttributes |= TypeAttributes.Sealed;
                    }
                }
            }

            if (TypeSymbol is SourceUnionSymbol unionSymbol)
            {
                var unionNamed = (NamedTypeSymbol)unionSymbol;
                if (unionNamed.TypeKind == TypeKind.Struct)
                {
                    typeAttributes &= ~TypeAttributes.LayoutMask;
                    typeAttributes |= UnionLayout.UseExplicit(unionSymbol)
                        ? TypeAttributes.ExplicitLayout
                        : TypeAttributes.SequentialLayout;
                }
            }
        }

        if (TypeSymbol.BaseType?.Name == "Enum")
        {
            var enumType = (NamedTypeSymbol)TypeSymbol;
            var accessibilityAttributes = TypeMetadataEmission.Visibility(enumType);
            var enumAttributes = accessibilityAttributes | TypeAttributes.Sealed | TypeAttributes.Serializable;
            if (enumType.ContainingType is NamedTypeSymbol enumContainingType)
            {
                var containingGenerator = CodeGen.GetOrCreateTypeGenerator(enumContainingType);
                if (containingGenerator.TypeBuilder is null)
                    containingGenerator.DefineTypeBuilder();

                TypeBuilder = containingGenerator.TypeBuilder!.DefineNestedType(
                    TypeMetadataEmission.NestedName(enumType),
                    enumAttributes,
                    ResolveClrType(TypeSymbol.BaseType!));
            }
            else
            {
                TypeBuilder = CodeGen.ModuleBuilder.DefineType(
                    enumType.ToFullyQualifiedMetadataName(),
                    enumAttributes,
                    ResolveClrType(TypeSymbol.BaseType!));
            }

            // Add value__ using the enum's bound underlying type
            // Defaults to Int32 if no explicit underlying type was specified
            var enumUnderlyingTypeSymbol =
                (TypeSymbol as NamedTypeSymbol)?.EnumUnderlyingType
               ?? Compilation.GetSpecialType(SpecialType.System_Int32);

            var runtimeUnderlyingType = ResolveClrType(enumUnderlyingTypeSymbol);

            TypeBuilder.DefineField(
                "value__",
                runtimeUnderlyingType,
                FieldAttributes.Public | FieldAttributes.SpecialName | FieldAttributes.RTSpecialName
            );

            TypeAttributeEmission.ApplyCommon(this, TypeBuilder);
            return;
        }

        TypeBuilder? containingTypeBuilder = null;
        if (!hoistNestedSealedHierarchyCase &&
            TypeSymbol is NamedTypeSymbol namedTypeWithMetadataOwner &&
            TypeMetadataEmission.Owner(namedTypeWithMetadataOwner) is NamedTypeSymbol containingType)
        {
            var containingGenerator = CodeGen.GetOrCreateTypeGenerator(containingType);
            if (containingGenerator.TypeBuilder is null)
                containingGenerator.DefineTypeBuilder();

            containingTypeBuilder = containingGenerator.TypeBuilder;
        }

        var syntaxReference = TypeSymbol.DeclaringSyntaxReferences.FirstOrDefault();
        if (syntaxReference is not null)
        {
            if (TypeSymbol is NamedTypeSymbol nt && nt.TypeKind == TypeKind.Interface)
            {
                if (containingTypeBuilder is not null)
                {
                    var nestedName = TypeMetadataEmission.NestedName(nt);
                    TypeBuilder = containingTypeBuilder.DefineNestedType(
                        nestedName,
                        typeAttributes);
                }
                else
                {
                    var interfaceName = hoistNestedSealedHierarchyCase
                        ? TypeMetadataEmission.HoistedName(nt)
                        : nt.ToFullyQualifiedMetadataName();
                    TypeBuilder = CodeGen.ModuleBuilder.DefineType(
                        interfaceName,
                        hoistNestedSealedHierarchyCase
                            ? TypeMetadataEmission.TopLevelVisibility(nt) | TypeAttributes.Interface | TypeAttributes.Abstract
                            : typeAttributes);
                }

                DefineTypeGenericParameters(nt);

                if (!nt.Interfaces.IsDefaultOrEmpty)
                {
                    foreach (var iface in InterfaceDispatchPlan.Collect(nt, null))
                        TypeBuilder.AddInterfaceImplementation(ResolveClrType(iface));
                }

                TypeAttributeEmission.ApplyCommon(this, TypeBuilder);
                TypeAttributeEmission.ApplyClosedHierarchy(this, TypeBuilder);
                return;
            }

            if (containingTypeBuilder is not null && TypeSymbol is NamedTypeSymbol nestedType)
            {
                var nestedName = TypeMetadataEmission.NestedName(nestedType);
                if (nestedType.TypeKind == TypeKind.Struct && TypeSymbol.BaseType is not null)
                {
                    TypeBuilder = containingTypeBuilder.DefineNestedType(
                        nestedName,
                        typeAttributes,
                        ResolveClrType(TypeSymbol.BaseType));
                }
                else
                {
                    TypeBuilder = containingTypeBuilder.DefineNestedType(
                        nestedName,
                        typeAttributes);
                }
            }
            else
            {
                if (!hoistNestedSealedHierarchyCase && TypeSymbol is NamedTypeSymbol sharedType &&
                    Portable.SourceTypePlan.TryCreate(sharedType, out var typePlan, Portable.ReflectionEmitCapabilities.Shared))
                {
                    TypeBuilder = typePlan!.Define(new Portable.ReflectionEmitTypeDefinitionBuilder(CodeGen.ModuleBuilder, typeAttributes));
                }
                else if (TypeSymbol is NamedTypeSymbol namedForDefinition &&
                    namedForDefinition.TypeKind == TypeKind.Struct &&
                    TypeSymbol.BaseType is not null)
                {
                    var structName = hoistNestedSealedHierarchyCase
                        ? TypeMetadataEmission.HoistedName(namedForDefinition)
                        : namedForDefinition.ToFullyQualifiedMetadataName();
                    TypeBuilder = CodeGen.ModuleBuilder.DefineType(
                        structName,
                        hoistNestedSealedHierarchyCase
                            ? TypeMetadataEmission.TopLevelVisibility(namedForDefinition) | (typeAttributes & ~TypeAttributes.VisibilityMask)
                            : typeAttributes,
                        ResolveClrType(TypeSymbol.BaseType));
                }
                else
                {
                    var typeName = hoistNestedSealedHierarchyCase && TypeSymbol is NamedTypeSymbol hoistedNamed
                        ? TypeMetadataEmission.HoistedName(hoistedNamed)
                        : ((NamedTypeSymbol)TypeSymbol).ToFullyQualifiedMetadataName();
                    TypeBuilder = CodeGen.ModuleBuilder.DefineType(
                        typeName,
                        hoistNestedSealedHierarchyCase && TypeSymbol is NamedTypeSymbol hoistedAccessibilityNamed
                            ? TypeMetadataEmission.TopLevelVisibility(hoistedAccessibilityNamed) | (typeAttributes & ~TypeAttributes.VisibilityMask)
                            : typeAttributes);
                }
            }

            if (TypeSymbol is NamedTypeSymbol namedType)
                DefineTypeGenericParameters(namedType);

            // Set base type after generic parameters are defined so type parameters (e.g. T) can be resolved.
            if (TypeSymbol is NamedTypeSymbol namedWithBase &&
                namedWithBase.TypeKind != TypeKind.Struct &&
                TypeSymbol.BaseType is not null)
                TypeBuilder!.SetParent(ResolveClrType(TypeSymbol.BaseType));

        }
        else if (TypeSymbol is NamedTypeSymbol synthesizedType)
        {
            var synthesizedAttributes = TypeMetadataEmission.Visibility(synthesizedType);

            if (synthesizedType.TypeKind == TypeKind.Interface)
                synthesizedAttributes |= TypeAttributes.Interface | TypeAttributes.Abstract;
            else if (synthesizedType.TypeKind == TypeKind.Struct)
            {
                if (synthesizedType is SynthesizedAsyncStateMachineTypeSymbol)
                    synthesizedAttributes |= TypeAttributes.Class | TypeAttributes.Sealed | TypeAttributes.AutoLayout | TypeAttributes.AnsiClass | TypeAttributes.BeforeFieldInit;
                else
                    synthesizedAttributes |= TypeAttributes.Class | TypeAttributes.Sealed | TypeAttributes.SequentialLayout | TypeAttributes.AnsiClass;
            }
            else
            {
                synthesizedAttributes |= TypeAttributes.Class;

                if (synthesizedType.IsAbstract)
                    synthesizedAttributes |= TypeAttributes.Abstract;

                if (synthesizedType.IsClosed)
                    synthesizedAttributes |= TypeAttributes.Sealed;
            }

            TypeBuilder? synthesizedContainingBuilder = null;
            if (synthesizedType.ContainingType is NamedTypeSymbol synthesizedContainingType)
            {
                var containingGenerator = CodeGen.GetOrCreateTypeGenerator(synthesizedContainingType);
                if (containingGenerator.TypeBuilder is null)
                    containingGenerator.DefineTypeBuilder();

                synthesizedContainingBuilder = containingGenerator.TypeBuilder;
            }

            if (synthesizedContainingBuilder is not null)
            {
                var nestedName = TypeMetadataEmission.NestedName(synthesizedType);
                if (synthesizedType.TypeKind == TypeKind.Struct && synthesizedType.BaseType is not null)
                {
                    TypeBuilder = synthesizedContainingBuilder.DefineNestedType(
                        nestedName,
                        synthesizedAttributes,
                        ResolveClrType(synthesizedType.BaseType));
                }
                else
                {
                    TypeBuilder = synthesizedContainingBuilder.DefineNestedType(
                        nestedName,
                        synthesizedAttributes);
                }
            }
            else
            {
                var synthesizedMetadataName = synthesizedType is SynthesizedUnionCompanionTypeSymbol
                    ? synthesizedType.ToFullyQualifiedMetadataName()
                    : synthesizedType.MetadataName;

                if (synthesizedType.TypeKind == TypeKind.Struct && synthesizedType.BaseType is not null)
                {
                    TypeBuilder = CodeGen.ModuleBuilder.DefineType(
                        synthesizedMetadataName,
                        synthesizedAttributes,
                        ResolveClrType(synthesizedType.BaseType));
                }
                else
                {
                    TypeBuilder = CodeGen.ModuleBuilder.DefineType(
                        synthesizedMetadataName,
                        synthesizedAttributes);
                }
            }

            DefineTypeGenericParameters(synthesizedType);

            // Set base type after generic parameters are defined so type parameters can be resolved.
            if (synthesizedType.TypeKind != TypeKind.Struct &&
                synthesizedType.BaseType is not null)
                TypeBuilder!.SetParent(ResolveClrType(synthesizedType.BaseType));
        }

        if (TypeSymbol is NamedTypeSymbol nt2 && !nt2.Interfaces.IsDefaultOrEmpty)
        {
            foreach (var iface in GetProjectedInterfaces(nt2))
                TypeBuilder.AddInterfaceImplementation(ResolveClrType(iface));
        }

        var hasRavenStructuredDisplay = TypeSymbol is SourceUnionSymbol or
            SourceUnionCaseTypeSymbol or
            SourceNamedTypeSymbol { IsRecord: true };
        if (hasRavenStructuredDisplay &&
            RavenRuntimeTypeNames.GetStructuredDisplayInterface(Compilation) is { } structuredDisplayInterface)
        {
            TypeBuilder.AddInterfaceImplementation(ResolveClrType(structuredDisplayInterface));
        }

        TypeAttributeEmission.ApplyOrdinary(this, TypeBuilder!);
    }

    private bool _ravenUnionCaseAttributesApplied;

    internal void ApplyDeferredTypeBuilderAttributes()
    {
        if (!_ravenUnionCaseAttributesApplied && TypeBuilder is { } builder && TypeSymbol is SourceUnionSymbol union)
            _ravenUnionCaseAttributesApplied = TypeAttributeEmission.ApplyUnionCases(CodeGen, builder, union);
    }

    private void DefineTypeGenericParameters(NamedTypeSymbol namedType)
    {
        if (TypeBuilder is not null)
            _inheritedTypeParameters = TypeParameterEmission.Define(CodeGen, TypeBuilder, namedType);
    }

    internal FieldBuilder EnsureFieldBuilder(SourceFieldSymbol fieldSymbol)
    {
        ArgumentNullException.ThrowIfNull(fieldSymbol);
        return EnsureFieldBuilder(fieldSymbol, fieldSymbol);
    }

    internal FieldBuilder EnsureFieldBuilder(FieldSymbol field, SourceSymbol source)
    {
        if (_fieldBuilders.TryGetValue(field, out var existing))
            return existing;

        if (TypeBuilder is null)
            DefineTypeBuilder();

        var owner = TypeBuilder ?? throw new InvalidOperationException("Type builder must be defined before creating field builders.");
        var builder = FieldMetadataEmission.Define(this, owner, field);
        _fieldBuilders[field] = builder;
        CodeGen.AddMemberBuilder(source, builder);
        return builder;
    }

    public void DefineMemberBuilders()
    {
        if (_memberBuildersDefined)
            return;

        _memberBuildersDefined = true;
        TypeMemberEmission.Define(this, _extensionGroup);
    }

    public void EmitMemberILBodies() => TypeMemberEmission.EmitBodies(this);

    public Type CreateType()
    {
        _closures?.CreateTypes();
        _extensionGroup?.CreateTypes();
        Type ??= TypeBuilder!.CreateType();
        ReleaseInheritedGenericParameters();
        return Type!;
    }

    internal void ApplyExtensionMarkerNameAttribute(MethodSymbol method, Action<CustomAttributeBuilder> apply)
    {
        if (_extensionGroup?.Marker is { } marker && method.MethodKind is not (MethodKind.Constructor or MethodKind.StaticConstructor))
            apply(marker);
    }

    internal void ApplyExtensionMarkerNameAttribute(PropertySymbol property, Action<CustomAttributeBuilder> apply)
    {
        if (_extensionGroup?.Marker is { } marker)
            apply(marker);
    }

    internal ImmutableArray<TypeParameterSymbol> GetExtensionTypeParameters()
        => TypeSymbol is SourceNamedTypeSymbol sourceType && sourceType.IsExtensionDeclaration
            ? sourceType.TypeParameters
            : ImmutableArray<TypeParameterSymbol>.Empty;

    private void ReleaseInheritedGenericParameters()
    {
        if (_releasedInheritedTypeParameters)
            return;

        if (!_inheritedTypeParameters.IsDefaultOrEmpty)
            CodeGen.UnregisterGenericParameters(_inheritedTypeParameters);

        _releasedInheritedTypeParameters = true;
    }

    public bool HasMethodGenerator(MethodSymbol methodSymbol)
    {
        return _methodGenerators.ContainsKey(methodSymbol);
    }

    public MethodGenerator? GetMethodGenerator(MethodSymbol methodSymbol)
    {
        return _methodGenerators.TryGetValue(methodSymbol, out var generator)
            ? generator
            : null;
    }

    public void Add(MethodSymbol methodSymbol, MethodGenerator methodGenerator)
    {
        _methodGenerators[methodSymbol] = methodGenerator;
    }

    public bool TryGetLambdaClosure(LambdaSymbol lambda, out LambdaClosure closure)
    {
        closure = _closures?.FindLambda(lambda)!;
        return closure is not null;
    }

    public bool TryGetMethodClosure(MethodSymbol method, out LambdaClosure closure)
    {
        closure = _closures?.FindMethod(method)!;
        if (closure is not null)
            return true;

        if (TypeSymbol is SynthesizedAsyncStateMachineTypeSymbol machine &&
            machine.AsyncMethod.ContainingType is { } owner &&
            !SymbolEqualityComparer.Default.Equals(owner, TypeSymbol))
            return CodeGen.GetOrCreateTypeGenerator(owner).TryGetMethodClosure(method, out closure);

        return false;
    }

    internal LambdaClosure EnsureLambdaClosure(SourceLambdaSymbol lambda) => Closures.EnsureLambda(lambda);

    internal LambdaClosure EnsureMethodClosure(SourceMethodSymbol method, ImmutableArray<Symbol> captures) =>
        Closures.EnsureMethod(method, captures);

    internal LambdaClosure EnsureSharedMethodClosure(MethodSymbol owner, ImmutableArray<Symbol> captures,
        IReadOnlyList<LambdaSymbol> lambdas, IReadOnlyList<SourceMethodSymbol>? localFunctions = null) =>
        Closures.Share(owner, captures, lambdas, localFunctions);

    public Type ResolveClrType(TypeSymbol typeSymbol)
    {
        return TypeSymbolExtensionsForCodeGen.GetClrType(typeSymbol, CodeGen);
    }

    internal int NextClosureOrdinal() => _lambdaClosureOrdinal++;

    internal ImmutableArray<TypeParameterSymbol> GetLexicalMethodTypeParameters(MethodSymbol owner) =>
        ClosureFrameEmission.LexicalParameters(this, owner);

    internal LambdaClosure CreateClosure(MethodSymbol owner, ImmutableArray<Symbol> capturedVariables, bool useOwnerFrame) =>
        ClosureFrameEmission.Create(this, owner, capturedVariables, useOwnerFrame);

    private ImmutableArray<NamedTypeSymbol> _projectedInterfaces;
    private InterfaceDispatchPlan? _dispatch;

    private ImmutableArray<NamedTypeSymbol> GetProjectedInterfaces(NamedTypeSymbol named)
    {
        if (_projectedInterfaces.IsDefault)
            _projectedInterfaces = InterfaceDispatchPlan.Collect(named, Compilation);
        return _projectedInterfaces;
    }

    internal InterfaceDispatchPlan? GetDispatch(NamedTypeSymbol named)
    {
        var interfaces = GetProjectedInterfaces(named);
        return interfaces.IsEmpty ? null : _dispatch ??= InterfaceDispatchPlan.Create(named, interfaces);
    }

    internal void PrepareInheritedInterfaceSlots() => InterfaceSlotEmission.Prepare(this);

    internal void AddInheritedSlot(MethodSymbol definition) =>
        (_inheritedInterfaceSlots ??= new(SymbolEqualityComparer.Default)).Add(definition);

    internal void AddInterfaceForwarder(InterfaceForwarder forwarder) =>
        (_importedInterfaceForwarders ??= []).Add(forwarder);

    internal bool ImplementsInterfaceMethod(MethodSymbol methodSymbol) =>
        InterfaceSlotEmission.Implements(this, methodSymbol, _inheritedInterfaceSlots);

    internal void CompleteInterfaceImplementations()
    {
        if (TypeBuilder is not null && TypeSymbol is NamedTypeSymbol { TypeKind: not TypeKind.Interface } named)
            OverrideEmission.Complete(this, TypeBuilder, named, GetDispatch(named), _importedInterfaceForwarders);
    }

    // A state machine holds the derived receiver in a field. The CLI requires
    // a direct call to a virtual base member to use the calling method's own this.
    internal MethodBuilder GetOrCreateBaseCallBridge(MethodSymbol method, MethodInfo target)
    {
        _baseCallBridges ??= new(SymbolEqualityComparer.Default);
        if (_baseCallBridges.TryGetValue(method, out var existing))
            return existing;

        var bridge = OverrideEmission.DefineBridge(this, $"<>__baseCall{_baseCallBridges.Count}", 0, method, target);
        _baseCallBridges.Add(method, bridge);
        return bridge;
    }

    internal Type GetParameterClrType(ParameterSymbol parameter)
    {
        var parameterType = ResolveClrType(parameter.Type);
        return parameter.RefKind is RefKind.Ref or RefKind.Out or RefKind.In or RefKind.RefReadOnly or RefKind.RefReadOnlyParameter
            ? parameterType.MakeByRefType()
            : parameterType;
    }

    internal Type GetMethodReturnClrType(TypeSymbol returnType)
        => returnType.SpecialType == SpecialType.System_Unit
            ? typeof(void)
            : ResolveClrType(returnType);
}
