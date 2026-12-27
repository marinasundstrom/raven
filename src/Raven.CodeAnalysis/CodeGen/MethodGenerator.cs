using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis.CodeGen;

internal class MethodGenerator
{
    private const int RuntimeAsyncMethodImplBit = 0x2000;
    private static readonly MethodImplAttributes RuntimeAsyncMethodImplFlag = ResolveRuntimeAsyncMethodImplFlag();
    private readonly List<(ParameterSymbol Symbol, ParameterBuilder Builder)> _parameterBuilders = new();
    private bool _bodyEmitted;
    private bool _interfaceDeclarationOnly;
    private Compilation _compilation;
    private LambdaClosure? _lambdaClosure;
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

    internal void SetLambdaClosure(LambdaClosure closure)
    {
        _lambdaClosure = closure;
    }

    public Compilation Compilation => _compilation ??= TypeGenerator.Compilation;
    public TypeGenerator TypeGenerator { get; }
    public MethodSymbol MethodSymbol { get; }
    public MethodBase MethodBase { get; private set; }
    internal LambdaClosure? LambdaClosure => _lambdaClosure;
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
        var closureAliasTypes = _lambdaClosure?.AliasRuntimeTypes;

        if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
            TypeGenerator.CodeGen.RegisterGenericParameterAliases(closureAliasParameters, closureAliasTypes);

        try
        {
            var attributes = MethodDefinitionEmission.Attributes(TypeGenerator, MethodSymbol,
                targetTypeBuilder.IsInterface, _lambdaClosure is not null, out _interfaceDeclarationOnly);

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
                // Accessors and operators must retain the value type required by their CLI signature.
                var neverReturnsVoid = MethodSymbol.ReturnType.IsNever() &&
                    MethodSymbol.MethodKind is MethodKind.Function or MethodKind.Ordinary or MethodKind.ExplicitInterfaceImplementation;
                var emittedMethodName = MethodDefinitionEmission.MethodName(MethodSymbol);

                MethodBuilder methodBuilder;
                var sharedSignatureDefined = false;
                if (hasPInvokeSignature)
                {
                    var returnType = (MethodSymbol.ReturnType.SpecialType == SpecialType.System_Unit || neverReturnsVoid)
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
                else if (!neverReturnsVoid && _lambdaClosure is null && !MethodSymbol.IsExtern && !MethodSymbol.IsGenericMethod &&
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
                        var returnType = (MethodSymbol.ReturnType.SpecialType == SpecialType.System_Unit || neverReturnsVoid)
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

            if (MethodBase is MethodBuilder neverMethod && MethodSymbol.ReturnType.IsNever())
                neverMethod.SetCustomAttribute(new CustomAttributeBuilder(
                    typeof(System.Diagnostics.CodeAnalysis.DoesNotReturnAttribute).GetConstructor(Type.EmptyTypes)!, []));

            ParameterMetadataEmission.DefineReturn(TypeGenerator.CodeGen, MethodBase, MethodSymbol);
        }
        finally
        {
            if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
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
            var parameterBuilder = ParameterMetadataEmission.Define(TypeGenerator.CodeGen, MethodBase, i, parameterSymbol);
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

        StateMachineMetadata.Apply(TypeGenerator.CodeGen, MethodSymbol, MethodBase);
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

        if (_interfaceDeclarationOnly || MethodSymbol.IsAbstract || MethodSymbol.IsExtern)
        {
            _bodyEmitted = true;
            return;
        }

        if (!_liftedExtensionParameters.IsDefaultOrEmpty && _liftedExtensionBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_liftedExtensionParameters, _liftedExtensionBuilders);
        if (!_methodTypeParameters.IsDefaultOrEmpty && _methodTypeBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_methodTypeParameters, _methodTypeBuilders);
        var closureAliasParameters = GetClosureAliasTypeParameters();
        var closureAliasTypes = _lambdaClosure?.AliasRuntimeTypes;
        if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
            TypeGenerator.CodeGen.RegisterGenericParameterAliases(closureAliasParameters, closureAliasTypes);

        try
        {
            var bodyGenerator = new MethodBodyGenerator(this);
            bodyGenerator.Emit();
        }
        finally
        {
            if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
                TypeGenerator.CodeGen.UnregisterGenericParameters(closureAliasParameters);
            if (!_liftedExtensionParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_liftedExtensionParameters);
            if (!_methodTypeParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_methodTypeParameters);
        }
        _bodyEmitted = true;
    }

    internal void EmitLambdaBody(BoundFunctionExpression lambda, LambdaClosure? closure)
    {
        if (_bodyEmitted)
            return;

        if (!_liftedExtensionParameters.IsDefaultOrEmpty && _liftedExtensionBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_liftedExtensionParameters, _liftedExtensionBuilders);
        if (!_methodTypeParameters.IsDefaultOrEmpty && _methodTypeBuilders is not null)
            TypeGenerator.CodeGen.RegisterGenericParameters(_methodTypeParameters, _methodTypeBuilders);
        var closureAliasParameters = closure?.AliasTypeParameters ?? ImmutableArray<TypeParameterSymbol>.Empty;
        var closureAliasTypes = closure?.AliasRuntimeTypes;
        if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
            TypeGenerator.CodeGen.RegisterGenericParameterAliases(closureAliasParameters, closureAliasTypes);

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
            new MethodBodyGenerator(this).EmitLambda(lambda, closure, rewrittenBody);
            _bodyEmitted = true;
        }
        finally
        {
            if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
                TypeGenerator.CodeGen.UnregisterGenericParameters(closureAliasParameters);
            if (!_liftedExtensionParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_liftedExtensionParameters);
            if (!_methodTypeParameters.IsDefaultOrEmpty)
                TypeGenerator.CodeGen.UnregisterGenericParameters(_methodTypeParameters);
        }
    }

    private ImmutableArray<TypeParameterSymbol> GetClosureAliasTypeParameters()
        => _lambdaClosure?.AliasTypeParameters ?? ImmutableArray<TypeParameterSymbol>.Empty;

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
