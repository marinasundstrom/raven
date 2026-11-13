using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.ComponentModel;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.InteropServices;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis.CodeGen;

internal class MethodGenerator
{
    private const int RuntimeAsyncMethodImplBit = 0x2000;
    private static readonly MethodImplAttributes RuntimeAsyncMethodImplFlag = ResolveRuntimeAsyncMethodImplFlag();
    private readonly List<(ParameterSymbol Symbol, ParameterBuilder Builder)> _parameterBuilders = new();
    private bool _bodyEmitted;
    private Compilation _compilation;
    private TypeGenerator.LambdaClosure? _lambdaClosure;
    private ImmutableArray<TypeParameterSymbol> _liftedExtensionParameters = ImmutableArray<TypeParameterSymbol>.Empty;
    private GenericTypeParameterBuilder[]? _liftedExtensionBuilders;
    private ImmutableArray<TypeParameterSymbol> _methodTypeParameters = ImmutableArray<TypeParameterSymbol>.Empty;
    private GenericTypeParameterBuilder[]? _methodTypeBuilders;

    public MethodGenerator(TypeGenerator typeGenerator, MethodSymbol methodSymbol, IILBuilderFactory? ilBuilderFactory = null)
    {
        TypeGenerator = typeGenerator;
        MethodSymbol = methodSymbol;
        ILBuilderFactory = ilBuilderFactory ?? typeGenerator.CodeGen.ILBuilderFactory;
    }

    public IILBuilderFactory ILBuilderFactory { get; }

    internal void SetLambdaClosure(TypeGenerator.LambdaClosure closure)
    {
        _lambdaClosure = closure;
    }

    public Compilation Compilation => _compilation ??= TypeGenerator.Compilation;
    public TypeGenerator TypeGenerator { get; }
    public MethodSymbol MethodSymbol { get; }
    public MethodBase MethodBase { get; private set; }
    internal TypeGenerator.LambdaClosure? LambdaClosure => _lambdaClosure;
    public bool IsEntryPointCandidate { get; private set; }
    internal bool HasEmittedBody => _bodyEmitted;

    internal ImmutableArray<TypeParameterSymbol> LiftedLexicalParameters { get; private set; } = [];

    internal void DefineMethodBuilder()
    {
        var targetTypeBuilder = _lambdaClosure?.TypeBuilder ?? TypeGenerator.TypeBuilder
            ?? throw new InvalidOperationException("Type builder must be defined before creating method builders.");
        LiftedLexicalParameters = TypeGenerator.GetLexicalMethodTypeParameters(MethodSymbol)
            .Except<TypeParameterSymbol>(GetClosureAliasTypeParameters(), SymbolEqualityComparer.Default).ToImmutableArray();
        var closureAliasParameters = GetClosureAliasTypeParameters();
        var closureAliasTypes = GetClosureAliasRuntimeTypes();

        if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
            TypeGenerator.CodeGen.RegisterGenericParameterAliases(closureAliasParameters, closureAliasTypes);

        try
        {
            var isExplicitInterfaceImplementation = MethodSymbol.MethodKind == MethodKind.ExplicitInterfaceImplementation
                || !MethodSymbol.ExplicitInterfaceImplementations.IsDefaultOrEmpty;

            MethodAttributes attributes = MethodAttributes.HideBySig | GetMethodAccessibilityAttributes(MethodSymbol);

            if (_lambdaClosure is not null)
                attributes = (attributes & ~MethodAttributes.MemberAccessMask) | MethodAttributes.Public;

            if (MethodSymbol.MethodKind is MethodKind.PropertyGet or MethodKind.PropertySet or MethodKind.InitOnly or MethodKind.EventAdd or MethodKind.EventRemove or MethodKind.Conversion or MethodKind.UserDefinedOperator)
                attributes |= MethodAttributes.SpecialName;

            // Closure methods belong to their emitted carrier, even inside an interface.
            var isInterfaceMethod = targetTypeBuilder.IsInterface;
            var hasInterfaceBody = isInterfaceMethod && HasInterfaceMethodBody(MethodSymbol);

            if (isExplicitInterfaceImplementation)
            {
                attributes |= MethodAttributes.Virtual | MethodAttributes.Final | MethodAttributes.NewSlot;
            }
            else if (isInterfaceMethod)
            {
                if (!hasInterfaceBody)
                    attributes |= MethodAttributes.Abstract | MethodAttributes.Virtual | MethodAttributes.NewSlot;
                else if (!MethodSymbol.IsStatic && MethodSymbol.DeclaredAccessibility != Accessibility.Private && !MethodSymbol.IsFinal)
                    attributes |= MethodAttributes.Virtual | MethodAttributes.NewSlot;

                if ((attributes & MethodAttributes.Virtual) != 0 &&
                    MethodSymbol.DeclaredAccessibility is Accessibility.Internal or Accessibility.ProtectedAndInternal)
                    attributes |= MethodAttributes.CheckAccessOnOverride;
            }
            else
            {
                if (!MethodSymbol.IsStatic && !MethodSymbol.IsAbstract && !MethodSymbol.IsVirtual &&
                    !MethodSymbol.IsOverride && TypeGenerator.ImplementsInterfaceMethod(MethodSymbol))
                {
                    attributes |= MethodAttributes.Virtual | MethodAttributes.Final | MethodAttributes.NewSlot;
                }
                else
                {
                    if (MethodSymbol.IsAbstract)
                    {
                        attributes |= MethodAttributes.Abstract | MethodAttributes.Virtual;
                        if (!MethodSymbol.IsOverride)
                            attributes |= MethodAttributes.NewSlot;
                    }
                    else if (MethodSymbol.IsVirtual)
                    {
                        attributes |= MethodAttributes.Virtual;

                        if (!MethodSymbol.IsOverride)
                            attributes |= MethodAttributes.NewSlot;
                    }

                    if (MethodSymbol is SourceMethodSymbol { OverriddenMethod: { } overridden } &&
                        TypeGenerator.Compilation.IsCovariantMethodReturn(overridden.ReturnType, MethodSymbol.ReturnType))
                        attributes |= MethodAttributes.NewSlot;

                    if (MethodSymbol.IsOverride && MethodSymbol.IsFinal)
                        attributes |= MethodAttributes.Final;
                }
            }

            if (MethodSymbol.IsStatic)
                attributes |= MethodAttributes.Static;

            var parameterTypes = Array.Empty<Type>();

            if (MethodSymbol.MethodKind is MethodKind.Constructor or MethodKind.StaticConstructor)
            {
                parameterTypes = BuildParameterTypes();

                if (MethodSymbol.MethodKind == MethodKind.StaticConstructor)
                    MethodBase = targetTypeBuilder.DefineTypeInitializer();
                else
                    MethodBase = targetTypeBuilder
                        .DefineConstructor(attributes, CallingConventions.Standard, parameterTypes);
            }
            else
            {
                var methodAttributes = MethodSymbol.GetAttributes();
                var dllImportData = default(DllImportData);
                var hasPInvokeSignature = MethodSymbol.IsExtern
                    && !MethodSymbol.IsGenericMethod
                    && TryGetDllImportData(methodAttributes, out dllImportData);
                var emittedMethodName = GetEmittedMethodName(MethodSymbol);

                MethodBuilder methodBuilder;
                var sharedSignatureDefined = false;
                if (hasPInvokeSignature)
                {
                    var returnType = MethodSymbol.ReturnType.SpecialType == SpecialType.System_Unit
                        ? TypeSymbolExtensionsForCodeGen.GetClrType(Compilation.GetSpecialType(SpecialType.System_Void), TypeGenerator.CodeGen)
                        : ResolveClrType(MethodSymbol.ReturnType);

                    parameterTypes = BuildParameterTypes();

                    methodBuilder = targetTypeBuilder.DefinePInvokeMethod(
                        emittedMethodName,
                        dllImportData.LibraryName,
                        dllImportData.EntryPoint,
                        attributes,
                        CallingConventions.Standard,
                        returnType,
                        parameterTypes,
                        dllImportData.CallingConvention,
                        dllImportData.CharSet);

                    MethodBase = methodBuilder;
                }
                // Generic declarations use the registration below before resolving their signatures;
                // their bodies can still use the shared target-neutral plan.
                else if (_lambdaClosure is null && !MethodSymbol.IsExtern && !MethodSymbol.IsGenericMethod &&
                    MethodSymbol.MethodKind is (MethodKind.Ordinary or MethodKind.Function) &&
                    LiftedLexicalParameters.IsEmpty && TypeGenerator.GetExtensionTypeParameters().IsDefaultOrEmpty &&
                    Portable.SourceCallablePlan.TryCreate(MethodSymbol, out var declaration, Portable.ReflectionEmitCapabilities.Shared))
                {
                    var builder = new Portable.ReflectionEmitCallableDefinitionBuilder(targetTypeBuilder, attributes,
                        specialType => ResolveClrType(Compilation.GetSpecialType(specialType)), type => ResolveClrType(type));
                    methodBuilder = declaration!.Define(builder, emittedMethodName);
                    MethodBase = methodBuilder;
                    sharedSignatureDefined = true;
                }
                else
                {
                    methodBuilder = targetTypeBuilder
                        .DefineMethod(emittedMethodName,
                            attributes, CallingConventions.Standard);

                    MethodBase = methodBuilder;
                }

                var liftedTypeParameters = TypeGenerator.GetExtensionTypeParameters();
                var methodTypeParameters = MethodSymbol.TypeParameters;
                if (!liftedTypeParameters.IsDefaultOrEmpty &&
                    methodTypeParameters.Length >= liftedTypeParameters.Length &&
                    methodTypeParameters.Take(liftedTypeParameters.Length)
                        .Select(tp => tp.Name)
                        .SequenceEqual(liftedTypeParameters.Select(tp => tp.Name), StringComparer.Ordinal))
                {
                    liftedTypeParameters = ImmutableArray<TypeParameterSymbol>.Empty;
                }
                if (!liftedTypeParameters.IsDefaultOrEmpty &&
                    MethodSymbol.ContainingType is NamedTypeSymbol containingType &&
                    containingType.IsGenericType &&
                    containingType.TypeParameters.Length >= liftedTypeParameters.Length &&
                    containingType.TypeParameters.Take(liftedTypeParameters.Length)
                        .Select(tp => tp.Name)
                        .SequenceEqual(liftedTypeParameters.Select(tp => tp.Name), StringComparer.Ordinal))
                {
                    liftedTypeParameters = ImmutableArray<TypeParameterSymbol>.Empty;
                }
                liftedTypeParameters = liftedTypeParameters.AddRange(LiftedLexicalParameters);
                if (!liftedTypeParameters.IsDefaultOrEmpty || !methodTypeParameters.IsDefaultOrEmpty)
                {
                    var allParameters = liftedTypeParameters.AddRange(methodTypeParameters);
                    var genericBuilders = methodBuilder.DefineGenericParameters(allParameters.Select(tp => tp.Name).ToArray());

                    if (!liftedTypeParameters.IsDefaultOrEmpty)
                    {
                        var liftedBuilders = genericBuilders.Take(liftedTypeParameters.Length).ToArray();
                        _liftedExtensionParameters = liftedTypeParameters;
                        _liftedExtensionBuilders = liftedBuilders;
                        TypeGenerator.CodeGen.RegisterGenericParameters(liftedTypeParameters, liftedBuilders);
                    }

                    if (!methodTypeParameters.IsDefaultOrEmpty)
                    {
                        var methodBuilders = genericBuilders.Skip(liftedTypeParameters.Length).ToArray();
                        _methodTypeParameters = methodTypeParameters;
                        _methodTypeBuilders = methodBuilders;
                        TypeGenerator.CodeGen.RegisterGenericParameters(methodTypeParameters, methodBuilders);
                    }
                }

                try
                {
                    if (!hasPInvokeSignature && !sharedSignatureDefined)
                    {
                        var returnType = MethodSymbol.ReturnType.SpecialType == SpecialType.System_Unit
                            ? TypeSymbolExtensionsForCodeGen.GetClrType(Compilation.GetSpecialType(SpecialType.System_Void), TypeGenerator.CodeGen)
                            : ResolveClrType(MethodSymbol.ReturnType);

                        parameterTypes = BuildParameterTypes();

                        Type[]? requiredReturnMods =
                            MethodSymbol.MethodKind == MethodKind.InitOnly
                                ? new[] { typeof(System.Runtime.CompilerServices.IsExternalInit) }
                                : null;

                        methodBuilder.SetSignature(
                            returnType,
                            requiredReturnMods,
                            null,
                            parameterTypes,
                            null,
                            null);
                    }

                    if (MethodSymbol.IsExtern && !hasPInvokeSignature)
                    {
                        methodBuilder.SetImplementationFlags(MethodImplAttributes.Runtime | MethodImplAttributes.Managed);
                    }
                }
                finally
                {
                    if (!_liftedExtensionParameters.IsDefaultOrEmpty)
                        TypeGenerator.CodeGen.UnregisterGenericParameters(_liftedExtensionParameters);
                    if (!_methodTypeParameters.IsDefaultOrEmpty)
                        TypeGenerator.CodeGen.UnregisterGenericParameters(_methodTypeParameters);
                }
            }

            ParameterBuilder? returnParamBuilder = MethodBase is MethodBuilder methodBuilderInstance
                ? methodBuilderInstance.DefineParameter(0, ParameterAttributes.Retval, null)
                : ((ConstructorBuilder)MethodBase).DefineParameter(0, ParameterAttributes.Retval, null);

            TypeGenerator.CodeGen.ApplyNullableAttribute(
                MethodSymbol.ReturnType,
                returnParamBuilder.SetCustomAttribute);

            var tupleReturnAttr = TypeGenerator.CodeGen.CreateTupleElementNamesAttribute(MethodSymbol.ReturnType);
            if (tupleReturnAttr is not null)
                returnParamBuilder.SetCustomAttribute(tupleReturnAttr);

            var fixedReturnArrayAttr = TypeGenerator.CodeGen.CreateFixedLengthArrayAttribute(MethodSymbol.ReturnType);
            if (fixedReturnArrayAttr is not null)
                returnParamBuilder.SetCustomAttribute(fixedReturnArrayAttr);

            TypeGenerator.CodeGen.ApplyCustomAttributes(MethodSymbol.GetReturnTypeAttributes(), attribute => returnParamBuilder.SetCustomAttribute(attribute));
        }
        finally
        {
            if (!closureAliasParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(closureAliasParameters);
        }

        int i = 1;
        if (_lambdaClosure is not null && MethodSymbol.IsStatic && MethodBase is MethodBuilder closureMethod)
        {
            // Static captured local functions carry their environment as the first
            // argument. Parameter metadata and all argument accesses must share that offset.
            closureMethod.DefineParameter(i++, ParameterAttributes.None, "<closure>");
        }

        foreach (var parameterSymbol in MethodSymbol.Parameters)
        {
            ParameterAttributes attrs = ParameterAttributes.None;
            if (parameterSymbol.RefKind == RefKind.Out)
                attrs |= ParameterAttributes.Out;
            else if (parameterSymbol.RefKind == RefKind.In)
                attrs |= ParameterAttributes.In;
            if (parameterSymbol.HasExplicitDefaultValue)
            {
                attrs |= ParameterAttributes.Optional;
                if (parameterSymbol.ExplicitDefaultValue is not OptionNoneParameterDefaultValue)
                    attrs |= ParameterAttributes.HasDefault;
            }

            ParameterBuilder parameterBuilder;
            if (MethodBase is MethodBuilder mb)
                parameterBuilder = mb.DefineParameter(i, attrs, parameterSymbol.Name);
            else
                parameterBuilder = ((ConstructorBuilder)MethodBase).DefineParameter(i, attrs, parameterSymbol.Name);

            TypeGenerator.CodeGen.ApplyParamsAttribute(parameterSymbol, parameterBuilder.SetCustomAttribute);

            TypeGenerator.CodeGen.ApplyNullableAttribute(
                parameterSymbol.Type,
                parameterBuilder.SetCustomAttribute);

            var tupleNamesAttr = TypeGenerator.CodeGen.CreateTupleElementNamesAttribute(parameterSymbol.Type);
            if (tupleNamesAttr is not null)
                parameterBuilder.SetCustomAttribute(tupleNamesAttr);

            var patternAttribute = TypeGenerator.CodeGen.CreatePatternParameterAttribute(parameterSymbol);
            if (patternAttribute is not null)
                parameterBuilder.SetCustomAttribute(patternAttribute);

            var fixedLengthArrayAttr = TypeGenerator.CodeGen.CreateFixedLengthArrayAttribute(parameterSymbol.Type);
            if (fixedLengthArrayAttr is not null)
                parameterBuilder.SetCustomAttribute(fixedLengthArrayAttr);

            var hasImplicitScopedDefault =
                parameterSymbol.RefKind == RefKind.Out ||
                parameterSymbol.RefKind == RefKind.Ref &&
                SemanticFacts.MayBeRefLike(parameterSymbol.Type);
            if (parameterSymbol.ScopedKind != ScopedKind.None && !hasImplicitScopedDefault)
            {
                var scopedRefAttr = TypeGenerator.CodeGen.CreateScopedRefAttributeBuilder();
                if (scopedRefAttr is not null)
                    parameterBuilder.SetCustomAttribute(scopedRefAttr);
            }

            TypeGenerator.CodeGen.ApplyCustomAttributes(parameterSymbol.GetAttributes(), attribute => parameterBuilder.SetCustomAttribute(attribute));
            ApplyParameterDefaultValueIfAny(parameterBuilder, parameterSymbol);

            _parameterBuilders.Add((parameterSymbol, parameterBuilder));
            i++;
        }

        Action<CustomAttributeBuilder> applyMethodAttribute = MethodBase switch
        {
            MethodBuilder methodBuilder => methodBuilder.SetCustomAttribute,
            ConstructorBuilder constructorBuilder => constructorBuilder.SetCustomAttribute,
            _ => throw new InvalidOperationException("Unexpected method base type for attribute emission.")
        };

        var methodAttributesToEmit = MethodSymbol.GetAttributes();
        if (MethodSymbol.IsExtern)
        {
            methodAttributesToEmit = methodAttributesToEmit
                .Where(static attribute => !IsDllImportAttribute(attribute))
                .ToImmutableArray();
        }

        TypeGenerator.CodeGen.ApplyCustomAttributes(methodAttributesToEmit, applyMethodAttribute);
        TypeGenerator.ApplyExtensionMarkerNameAttribute(MethodSymbol, applyMethodAttribute);

        ApplyStateMachineMetadata(applyMethodAttribute);
        ApplyRuntimeAsyncMethodImplFlags();

        if (TypeGenerator.CodeGen.Compilation.IsEntryPointCandidate(MethodSymbol))
        {
            IsEntryPointCandidate = true;
        }

        Type[] BuildParameterTypes()
        {
            var builder = new List<Type>();

            if (_lambdaClosure is not null && MethodSymbol.IsStatic)
                builder.Add(_lambdaClosure.TypeBuilder);

            foreach (var parameter in MethodSymbol.Parameters)
            {
                var clrType = ResolveClrType(parameter.Type);
                if (parameter.RefKind is RefKind.Ref or RefKind.Out or RefKind.In or RefKind.RefReadOnly or RefKind.RefReadOnlyParameter)
                {
                    if (!clrType.IsByRef)
                        clrType = clrType.MakeByRefType();
                }
                builder.Add(clrType);
            }

            return builder.ToArray();
        }
    }

    private static string GetEmittedMethodName(MethodSymbol methodSymbol)
    {
        if (!string.IsNullOrWhiteSpace(methodSymbol.Name))
            return methodSymbol.Name;

        var declaration = methodSymbol.DeclaringSyntaxReferences
            .Select(r => r.GetSyntax())
            .FirstOrDefault();

        if (methodSymbol.MethodKind == MethodKind.Conversion &&
            declaration is ConversionOperatorDeclarationSyntax conversionDecl &&
            OperatorFacts.TryGetConversionOperatorMetadataName(conversionDecl, out var conversionMetadataName))
        {
            return conversionMetadataName;
        }

        if (methodSymbol.MethodKind == MethodKind.UserDefinedOperator &&
            declaration is OperatorDeclarationSyntax operatorDecl &&
            OperatorFacts.TryGetUserDefinedOperatorInfo(operatorDecl, out var operatorInfo))
        {
            return operatorInfo.MetadataName;
        }

        return methodSymbol.MetadataName;
    }

    private void ApplyStateMachineMetadata(Action<CustomAttributeBuilder> applyMethodAttribute)
    {
        ApplyAsyncStateMachineMetadata();
        ApplyIteratorStateMachineMetadata();

        void ApplyAsyncStateMachineMetadata()
        {
            if (!TryGetAsyncStateMachine(MethodSymbol, out var stateMachine))
                return;

            var codeGen = TypeGenerator.CodeGen;
            var compilation = Compilation;

            var systemTypeSymbol = compilation.GetSpecialType(SpecialType.System_Type);
            if (systemTypeSymbol is ErrorTypeSymbol)
                return;

            var stateMachineAttributeSymbol = compilation.GetSpecialType(SpecialType.System_Runtime_CompilerServices_AsyncStateMachineAttribute);
            if (stateMachineAttributeSymbol is not ErrorTypeSymbol)
            {
                var attributeType = codeGen.RuntimeSymbolResolver.GetType(stateMachineAttributeSymbol);
                var stateMachineCtor = attributeType.GetConstructors().SingleOrDefault(constructor =>
                    constructor.GetParameters() is [{ ParameterType.FullName: "System.Type" }]);
                if (stateMachineCtor is not null)
                {
                    var stateMachineTypeName = GetAssemblyQualifiedMetadataName(stateMachine);
                    ApplyMethodCustomAttribute(stateMachineCtor, stateMachineTypeName);
                }
            }

            var builderAttributeSymbol = compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.AsyncMethodBuilderAttribute");
            if (builderAttributeSymbol is not null && builderAttributeSymbol.TypeKind != TypeKind.Error)
            {
                var attributeType = codeGen.RuntimeSymbolResolver.GetType(builderAttributeSymbol);
                var builderCtor = attributeType.GetConstructors().SingleOrDefault(constructor =>
                    constructor.GetParameters() is [{ ParameterType.FullName: "System.Type" }]);
                if (builderCtor is not null)
                {
                    var builderTypeSymbol = stateMachine.SubstituteStateMachineTypeParameters(stateMachine.BuilderField.Type);
                    if (!ContainsMethodOwnedTypeParameters(builderTypeSymbol))
                    {
                        var builderTypeName = GetAssemblyQualifiedMetadataName(builderTypeSymbol);
                        ApplyMethodCustomAttribute(builderCtor, builderTypeName);
                    }
                }
            }
        }

        void ApplyIteratorStateMachineMetadata()
        {
            if (!TryGetIteratorStateMachine(MethodSymbol, out var stateMachine))
                return;

            var codeGen = TypeGenerator.CodeGen;
            var compilation = Compilation;

            var systemTypeSymbol = compilation.GetSpecialType(SpecialType.System_Type);
            if (systemTypeSymbol is ErrorTypeSymbol)
                return;

            var isAsyncIterator = stateMachine.IteratorKind is IteratorMethodKind.AsyncEnumerable or IteratorMethodKind.AsyncEnumerator;
            var stateMachineAttributeSymbol = isAsyncIterator
                ? compilation.GetTypeByMetadataName("System.Runtime.CompilerServices.AsyncIteratorStateMachineAttribute")
                : compilation.GetSpecialType(SpecialType.System_Runtime_CompilerServices_IteratorStateMachineAttribute);
            if (stateMachineAttributeSymbol is null or ErrorTypeSymbol)
                return;

            var attributeType = codeGen.RuntimeSymbolResolver.GetType(stateMachineAttributeSymbol);
            var stateMachineCtor = attributeType.GetConstructors().SingleOrDefault(constructor =>
                    constructor.GetParameters() is [{ ParameterType.FullName: "System.Type" }]);
            if (stateMachineCtor is null)
                return;

            var stateMachineTypeName = GetAssemblyQualifiedMetadataName(stateMachine);
            ApplyMethodCustomAttribute(stateMachineCtor, stateMachineTypeName);
        }
    }

    private static bool TryGetAsyncStateMachine(
        MethodSymbol method,
        out SynthesizedAsyncStateMachineTypeSymbol stateMachine)
    {
        switch (method)
        {
            case SourceMethodSymbol { AsyncStateMachine: { } sourceStateMachine }:
                stateMachine = sourceStateMachine;
                return true;
            case SourceLambdaSymbol { AsyncStateMachine: { } lambdaStateMachine }:
                stateMachine = lambdaStateMachine;
                return true;
            default:
                stateMachine = null!;
                return false;
        }
    }

    private static bool TryGetIteratorStateMachine(
        MethodSymbol method,
        out SynthesizedIteratorTypeSymbol stateMachine)
    {
        switch (method)
        {
            case SourceMethodSymbol { IteratorStateMachine: { } sourceStateMachine }:
                stateMachine = sourceStateMachine;
                return true;
            case SourceLambdaSymbol { IteratorStateMachine: { } lambdaStateMachine }:
                stateMachine = lambdaStateMachine;
                return true;
            default:
                stateMachine = null!;
                return false;
        }
    }

    private void ApplyRuntimeAsyncMethodImplFlags()
    {
        if (!Compilation.IsRuntimeAsyncEnabled)
            return;

        if (!MethodSymbol.IsAsync)
            return;

        if (MethodSymbol.IsIterator)
            return;

        if (AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, MethodSymbol.ReturnType) is null)
            return;

        if (MethodBase is not MethodBuilder methodBuilder)
            return;

        if (RuntimeAsyncMethodImplFlag == default)
            return;

        var currentFlags = methodBuilder.GetMethodImplementationFlags();
        methodBuilder.SetImplementationFlags(currentFlags | RuntimeAsyncMethodImplFlag);
    }

    private static MethodImplAttributes ResolveRuntimeAsyncMethodImplFlag()
        => Enum.TryParse<MethodImplAttributes>("Async", ignoreCase: false, out var flag)
            ? flag
            : (MethodImplAttributes)RuntimeAsyncMethodImplBit;

    private static bool ContainsMethodOwnedTypeParameters(TypeSymbol type)
    {
        return ContainsMethodOwnedTypeParameters(type, new HashSet<TypeSymbol>(SymbolEqualityComparer.Default));
    }

    private static bool ContainsMethodOwnedTypeParameters(TypeSymbol type, HashSet<TypeSymbol> visiting)
    {
        if (type is null)
            return false;

        if (!visiting.Add(type))
            return false;

        try
        {
            if (type is TypeParameterSymbol typeParameter)
                return typeParameter.OwnerKind == TypeParameterOwnerKind.Method;

            if (type is NamedTypeSymbol named && !named.TypeArguments.IsDefaultOrEmpty)
            {
                foreach (var argument in named.TypeArguments)
                {
                    if (ContainsMethodOwnedTypeParameters(argument, visiting))
                        return true;
                }
            }

            if (type is ArrayTypeSymbol array)
                return ContainsMethodOwnedTypeParameters(array.ElementType, visiting);

            if (type is PointerTypeSymbol pointer)
                return ContainsMethodOwnedTypeParameters(pointer.PointedAtType, visiting);

            if (type is AddressTypeSymbol address)
                return ContainsMethodOwnedTypeParameters(address.ReferencedType, visiting);

            return false;
        }
        finally
        {
            visiting.Remove(type);
        }
    }

    private void ApplyMethodCustomAttribute(ConstructorInfo constructor, string assemblyQualifiedTypeName)
    {
        var blob = CreateTypeArgumentAttributeBlob(assemblyQualifiedTypeName);

        switch (MethodBase)
        {
            case MethodBuilder methodBuilder:
                methodBuilder.SetCustomAttribute(constructor, blob);
                break;
            case ConstructorBuilder constructorBuilder:
                constructorBuilder.SetCustomAttribute(constructor, blob);
                break;
            default:
                throw new InvalidOperationException("Unexpected method base type for attribute emission.");
        }
    }

    private string GetAssemblyQualifiedMetadataName(TypeSymbol typeSymbol)
    {
        try
        {
            var runtimeType = TypeSymbolExtensionsForCodeGen.GetClrType(typeSymbol, TypeGenerator.CodeGen);
            if (runtimeType.AssemblyQualifiedName is string qualified && (!runtimeType.IsGenericType || !runtimeType.IsGenericTypeDefinition))
                return qualified;
        }
        catch
        {
            // Fall back to metadata formatting below when runtime types are unavailable (e.g., synthesized state machine types).
        }

        if (typeSymbol is NamedTypeSymbol named && named.IsGenericType && !named.IsUnboundGenericType)
        {
            var definition = named.ConstructedFrom;
            var metadataName = definition.ToFullyQualifiedMetadataName();

            var builder = new StringBuilder(metadataName);
            builder.Append('[');

            for (var i = 0; i < named.TypeArguments.Length; i++)
            {
                if (i > 0)
                    builder.Append(',');

                builder.Append('[');
                builder.Append(GetAssemblyQualifiedMetadataName(named.TypeArguments[i]));
                builder.Append(']');
            }

            builder.Append(']');

            var assemblyName = named.ContainingAssembly?.Name;
            return string.IsNullOrEmpty(assemblyName)
                ? builder.ToString()
                : $"{builder}, {assemblyName}";
        }

        var simpleName = typeSymbol.ToFullyQualifiedMetadataName();
        var simpleAssembly = typeSymbol.ContainingAssembly?.Name;

        return string.IsNullOrEmpty(simpleAssembly)
            ? simpleName
            : $"{simpleName}, {simpleAssembly}";
    }

    private static byte[] CreateTypeArgumentAttributeBlob(string assemblyQualifiedTypeName)
    {
        using var stream = new MemoryStream();

        stream.WriteByte(0x01); // Prolog
        stream.WriteByte(0x00);

        WriteSerString(stream, assemblyQualifiedTypeName);

        stream.WriteByte(0x00); // Named argument count (0)
        stream.WriteByte(0x00);

        return stream.ToArray();
    }

    private static void WriteSerString(Stream stream, string value)
    {
        if (value is null)
        {
            stream.WriteByte(0xFF);
            return;
        }

        var bytes = Encoding.UTF8.GetBytes(value);
        WriteCompressedUInt(stream, (uint)bytes.Length);
        stream.Write(bytes, 0, bytes.Length);
    }

    private static void WriteCompressedUInt(Stream stream, uint value)
    {
        if (value <= 0x7F)
        {
            stream.WriteByte((byte)value);
        }
        else if (value <= 0x3FFF)
        {
            stream.WriteByte((byte)((value >> 8) | 0x80));
            stream.WriteByte((byte)(value & 0xFF));
        }
        else if (value <= 0x1FFFFFFF)
        {
            stream.WriteByte((byte)((value >> 24) | 0xC0));
            stream.WriteByte((byte)((value >> 16) & 0xFF));
            stream.WriteByte((byte)((value >> 8) & 0xFF));
            stream.WriteByte((byte)(value & 0xFF));
        }
        else
        {
            throw new ArgumentOutOfRangeException(nameof(value), "Value is too large to be represented as a compressed unsigned integer.");
        }
    }

    private static MethodAttributes GetMethodAccessibilityAttributes(MethodSymbol methodSymbol)
    {
        return methodSymbol.DeclaredAccessibility switch
        {
            Accessibility.Public => MethodAttributes.Public,
            Accessibility.Private => MethodAttributes.Private,
            Accessibility.Internal => MethodAttributes.Assembly,
            Accessibility.ProtectedAndProtected => MethodAttributes.Family,
            Accessibility.ProtectedOrInternal => MethodAttributes.FamORAssem,
            Accessibility.ProtectedAndInternal => MethodAttributes.FamANDAssem,
            _ => MethodAttributes.Private
        };
    }

    public IEnumerable<ParameterBuilder> GetParameterBuilders()
    {
        foreach (var (_, builder) in _parameterBuilders)
            yield return builder;
    }

    public ParameterBuilder GetParameterBuilder(ParameterSymbol parameterSymbol)
    {
        foreach (var (symbol, builder) in _parameterBuilders)
        {
            if (ReferenceEquals(symbol, parameterSymbol) || SymbolEqualityComparer.Default.Equals(symbol, parameterSymbol))
                return builder;
        }

        var nameMatches = _parameterBuilders
            .Where(entry => string.Equals(entry.Symbol.Name, parameterSymbol.Name, StringComparison.Ordinal))
            .ToArray();
        // Skeleton and completed source method symbols can currently carry equivalent
        // parameter symbols across primary-constructor body binding. Prefer the single
        // emitted parameter with the same name until symbol completion owns that identity.
        if (nameMatches.Length == 1)
            return nameMatches[0].Builder;

        throw new KeyNotFoundException($"Missing parameter builder for '{parameterSymbol.Name}'.");
    }

    public void EmitBody()
    {
        if (_bodyEmitted)
            return;

        var isInterfaceMethod = MethodBase.DeclaringType?.IsInterface == true;

        if (isInterfaceMethod && !HasInterfaceMethodBody(MethodSymbol))
        {
            _bodyEmitted = true;
            return;
        }

        if (MethodSymbol.IsAbstract)
        {
            _bodyEmitted = true;
            return;
        }

        if (MethodSymbol.IsExtern)
        {
            _bodyEmitted = true;
            return;
        }

        if (!_liftedExtensionParameters.IsDefaultOrEmpty && _liftedExtensionBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_liftedExtensionParameters, _liftedExtensionBuilders);
        if (!_methodTypeParameters.IsDefaultOrEmpty && _methodTypeBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_methodTypeParameters, _methodTypeBuilders);
        var closureAliasParameters = GetClosureAliasTypeParameters();
        var closureAliasTypes = GetClosureAliasRuntimeTypes();
        if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
            TypeGenerator.CodeGen.RegisterGenericParameterAliases(closureAliasParameters, closureAliasTypes);

        try
        {
            var bodyGenerator = new MethodBodyGenerator(this);
            bodyGenerator.Emit();
        }
        finally
        {
            if (!closureAliasParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(closureAliasParameters);
            if (!_liftedExtensionParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_liftedExtensionParameters);
            if (!_methodTypeParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_methodTypeParameters);
        }
        _bodyEmitted = true;
    }

    internal void EmitLambdaBody(BoundFunctionExpression lambda, TypeGenerator.LambdaClosure? closure)
    {
        if (_bodyEmitted)
            return;

        if (!_liftedExtensionParameters.IsDefaultOrEmpty && _liftedExtensionBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_liftedExtensionParameters, _liftedExtensionBuilders);
        if (!_methodTypeParameters.IsDefaultOrEmpty && _methodTypeBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_methodTypeParameters, _methodTypeBuilders);
        var closureAliasParameters = closure?.AliasTypeParameters ?? ImmutableArray<TypeParameterSymbol>.Empty;
        var closureAliasTypes = GetClosureAliasRuntimeTypes(closure);
        if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
            TypeGenerator.CodeGen.RegisterGenericParameterAliases(closureAliasParameters, closureAliasTypes);

        var bodyGenerator = new MethodBodyGenerator(this);

        BoundBlockStatement? rewrittenBody = null;
        TypeSymbol? closureSelfType = null;

        if (lambda.Symbol is SourceLambdaSymbol sourceLambda && sourceLambda.IsIterator)
        {
            var block = ConvertToBlockStatement(sourceLambda, lambda.Body);
            if (closure is not null)
            {
                closureSelfType = closure.Symbol;
            }

            rewrittenBody = IteratorLowerer.Rewrite(sourceLambda, block, closureSelfType);
        }
        else if (!Compilation.IsRuntimeAsyncEnabled &&
                 lambda.Symbol is SourceLambdaSymbol sourceAsyncLambda &&
                 sourceAsyncLambda.IsAsync)
        {
            var block = ConvertToBlockStatement(sourceAsyncLambda, lambda.Body);
            if (closure is not null)
            {
                closureSelfType = closure.Symbol;
            }

            var rewritten = AsyncLowerer.Rewrite(
                sourceAsyncLambda,
                block,
                sourceAsyncLambda.AsyncStateMachine,
                closureSelfType);
            if (rewritten.StateMachine is not null)
            {
                if (TypeGenerator.CodeGen.TryGetRuntimeTypeForSymbol(rewritten.StateMachine, out var runtimeType))
                {
                    if (runtimeType is TypeBuilder builder)
                    {
                        PrintDebug($"Async lambda state machine builder: {builder.FullName ?? builder.Name} (IsCreated={builder.IsCreated()})");
                    }
                }
                else
                {
                    var stateMachineGenerator = TypeGenerator.CodeGen.GetOrCreateTypeGenerator(rewritten.StateMachine);
                    stateMachineGenerator.DefineTypeBuilder();
                    stateMachineGenerator.DefineMemberBuilders();
                    stateMachineGenerator.EmitMemberILBodies();
                    stateMachineGenerator.CreateType();
                }
            }

            rewrittenBody = rewritten.Body;
        }

        try
        {
            bodyGenerator.EmitLambda(lambda, closure, rewrittenBody);
            _bodyEmitted = true;
        }
        finally
        {
            if (!closureAliasParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(closureAliasParameters);
            if (!_liftedExtensionParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_liftedExtensionParameters);
            if (!_methodTypeParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_methodTypeParameters);
        }
    }

    private ImmutableArray<TypeParameterSymbol> GetClosureAliasTypeParameters()
        => _lambdaClosure?.AliasTypeParameters ?? ImmutableArray<TypeParameterSymbol>.Empty;

    private Type[]? GetClosureAliasRuntimeTypes(TypeGenerator.LambdaClosure? closure = null)
    {
        var targetClosure = closure ?? _lambdaClosure;
        if (targetClosure is null || targetClosure.AliasTypeParameters.IsDefaultOrEmpty)
            return null;

        return targetClosure.TypeBuilder
            .GetGenericArguments()
            .TakeLast(targetClosure.AliasTypeParameters.Length)
            .ToArray();
    }

    private static BoundBlockStatement ConvertToBlockStatement(SourceLambdaSymbol lambda, BoundExpression body)
    {
        if (body is BoundBlockExpression blockExpression)
            return new BoundBlockStatement(blockExpression.Statements, blockExpression.LocalsToDispose);

        if (lambda.ReturnType.SpecialType == SpecialType.System_Unit)
            return new BoundBlockStatement(new[] { new BoundExpressionStatement(body) });

        return new BoundBlockStatement(new[] { new BoundReturnStatement(body) });
    }

    public Type ResolveClrType(TypeSymbol typeSymbol)
    {
        return TypeSymbolExtensionsForCodeGen.GetClrType(typeSymbol, TypeGenerator.CodeGen);
    }

    public override string ToString() => this.MethodSymbol.ToDisplayString();

    private void ApplyParameterDefaultValueIfAny(ParameterBuilder parameterBuilder, ParameterSymbol parameterSymbol)
    {
        if (parameterBuilder is null)
            throw new ArgumentNullException(nameof(parameterBuilder));
        if (parameterSymbol is null)
            throw new ArgumentNullException(nameof(parameterSymbol));

        if (!parameterSymbol.HasExplicitDefaultValue)
            return;

        var defaultValue = parameterSymbol.ExplicitDefaultValue;

        if (defaultValue is OptionNoneParameterDefaultValue)
        {
            TypeGenerator.CodeGen.ApplyRavenOptionNoneDefaultValueAttribute(
                parameterBuilder.SetCustomAttribute);
            return;
        }

        // Mark as optional and attach default constant.

        // Reflection.Emit accepts null for reference/nullable defaults.
        // If the symbol uses Type.Missing / Missing.Value to represent “no default”, don't set a constant.
        if (ReferenceEquals(defaultValue, Type.Missing) || ReferenceEquals(defaultValue, System.Reflection.Missing.Value))
            return;

        parameterBuilder.SetConstant(defaultValue);

        // Some reflection consumers rely on attributes rather than Constant/HasDefault.
        // Emit both DefaultParameterValueAttribute and DefaultValueAttribute.
        var dpvCtor = typeof(DefaultParameterValueAttribute).GetConstructor(new[] { typeof(object) });
        if (dpvCtor is not null)
        {
            var dpvAttr = new CustomAttributeBuilder(dpvCtor, new object?[] { defaultValue });
            try
            {
                parameterBuilder.SetCustomAttribute(dpvAttr);
            }
            catch (NotImplementedException)
            {
                // Reflection.Emit can write the parameter constant but cannot encode every
                // primitive through DefaultParameterValueAttribute's object constructor.
            }
        }
    }

    private static bool HasInterfaceMethodBody(MethodSymbol methodSymbol)
    {
        foreach (var syntaxRef in methodSymbol.DeclaringSyntaxReferences)
        {
            var syntax = syntaxRef.GetSyntax();
            switch (syntax)
            {
                case MethodDeclarationSyntax methodDecl when methodDecl.Body is not null || methodDecl.ExpressionBody is not null:
                    return true;
                case FunctionStatementSyntax function when function.Body is not null || function.ExpressionBody is not null:
                    return true;
                case OperatorDeclarationSyntax operatorDecl when operatorDecl.Body is not null || operatorDecl.ExpressionBody is not null:
                    return true;
                case ConversionOperatorDeclarationSyntax conversionDecl when conversionDecl.Body is not null || conversionDecl.ExpressionBody is not null:
                    return true;
                case AccessorDeclarationSyntax accessorDecl when accessorDecl.Body is not null || accessorDecl.ExpressionBody is not null:
                    return true;
                case PropertyDeclarationSyntax propertyDecl when methodSymbol.MethodKind == MethodKind.PropertyGet && propertyDecl.ExpressionBody is not null:
                    return true;
                case IndexerDeclarationSyntax indexerDecl when methodSymbol.MethodKind == MethodKind.PropertyGet && indexerDecl.ExpressionBody is not null:
                    return true;
            }
        }

        return false;
    }

    private static bool IsDllImportAttribute(AttributeData attribute)
    {
        var metadataName = attribute.AttributeClass?.ToDisplayString() ?? string.Empty;
        if (string.Equals(metadataName, typeof(DllImportAttribute).FullName, StringComparison.Ordinal))
            return true;

        return string.Equals(attribute.AttributeClass?.Name, nameof(DllImportAttribute), StringComparison.Ordinal);
    }

    private static bool TryGetDllImportData(ImmutableArray<AttributeData> attributes, out DllImportData data)
    {
        foreach (var attribute in attributes)
        {
            if (!IsDllImportAttribute(attribute))
                continue;

            if (attribute.ConstructorArguments.IsDefaultOrEmpty ||
                attribute.ConstructorArguments[0].Value is not string libraryName ||
                string.IsNullOrWhiteSpace(libraryName))
            {
                continue;
            }

            var entryPoint = default(string);
            var charSet = CharSet.None;
            var callingConvention = CallingConvention.Winapi;

            foreach (var named in attribute.NamedArguments)
            {
                if (named.Key.Equals(nameof(DllImportAttribute.EntryPoint), StringComparison.Ordinal) &&
                    named.Value.Value is string configuredEntryPoint &&
                    !string.IsNullOrWhiteSpace(configuredEntryPoint))
                {
                    entryPoint = configuredEntryPoint;
                }
                else if (named.Key.Equals(nameof(DllImportAttribute.CharSet), StringComparison.Ordinal))
                {
                    charSet = CoerceEnumValue(named.Value, CharSet.None);
                }
                else if (named.Key.Equals(nameof(DllImportAttribute.CallingConvention), StringComparison.Ordinal))
                {
                    callingConvention = CoerceEnumValue(named.Value, CallingConvention.Winapi);
                }
            }

            data = new DllImportData(libraryName, entryPoint, callingConvention, charSet);
            return true;
        }

        data = default;
        return false;
    }

    private static TEnum CoerceEnumValue<TEnum>(TypedConstant constant, TEnum fallback)
        where TEnum : struct, Enum
    {
        if (constant.Value is TEnum enumValue)
            return enumValue;

        if (constant.Value is null)
            return fallback;

        try
        {
            var converted = Convert.ToInt32(constant.Value);
            return (TEnum)Enum.ToObject(typeof(TEnum), converted);
        }
        catch
        {
            return fallback;
        }
    }

    private readonly record struct DllImportData(
        string LibraryName,
        string? EntryPoint,
        CallingConvention CallingConvention,
        CharSet CharSet);
}
