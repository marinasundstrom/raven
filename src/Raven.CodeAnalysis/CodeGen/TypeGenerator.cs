using System;
using System.Collections.Generic;
using System.Collections.Immutable;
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
        var named = (NamedTypeSymbol)TypeSymbol;
        if (named is SourceNamedTypeSymbol { IsExtensionDeclaration: true } extension)
        {
            TypeBuilder = ExtensionGroupEmission.DefineContainer(this, extension);
            TypeAttributeEmission.ApplyCommon(this, TypeBuilder);
            TypeAttributeEmission.ApplyClosure(this, TypeBuilder);
            _extensionGroup = ExtensionGroupEmission.Define(this, TypeBuilder, extension);
            return;
        }

        var declared = !named.DeclaringSyntaxReferences.IsDefaultOrEmpty;
        TypeBuilder = TypeDefinitionEmission.Define(this, named, declared);
        if (named.TypeKind != TypeKind.Enum)
            _inheritedTypeParameters = TypeParameterEmission.Define(CodeGen, TypeBuilder, named);

        if (named.TypeKind is TypeKind.Delegate or TypeKind.Enum)
        {
            TypeAttributeEmission.ApplyCommon(this, TypeBuilder);
            return;
        }

        if (declared && named.TypeKind == TypeKind.Interface)
        {
            if (!named.Interfaces.IsDefaultOrEmpty)
            {
                foreach (var iface in InterfaceDispatchPlan.Collect(named, null))
                    TypeBuilder.AddInterfaceImplementation(ResolveClrType(iface));
            }

            TypeAttributeEmission.ApplyCommon(this, TypeBuilder);
            TypeAttributeEmission.ApplyClosedHierarchy(this, TypeBuilder);
            return;
        }

        if (named.TypeKind != TypeKind.Struct && named.BaseType is { } baseType)
            TypeBuilder.SetParent(ResolveClrType(baseType));

        if (!named.Interfaces.IsDefaultOrEmpty)
        {
            foreach (var iface in GetProjectedInterfaces(named))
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

        TypeAttributeEmission.ApplyOrdinary(this, TypeBuilder);
    }

    private bool _ravenUnionCaseAttributesApplied;

    internal void ApplyDeferredTypeBuilderAttributes()
    {
        if (!_ravenUnionCaseAttributesApplied && TypeBuilder is { } builder && TypeSymbol is SourceUnionSymbol union)
            _ravenUnionCaseAttributesApplied = TypeAttributeEmission.ApplyUnionCases(CodeGen, builder, union);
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
