using System;
using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.CodeGen.DebugUtils;

namespace Raven.CodeAnalysis.CodeGen;

internal class MethodGenerator(TypeGenerator typeGenerator, MethodSymbol methodSymbol, IILBuilderFactory? ilBuilderFactory = null)
{
    private MethodParameterEmission _parameters = new([], []);
    private bool _interfaceDeclarationOnly;
    private ImmutableArray<TypeParameterSymbol> _methodTypeParameters = ImmutableArray<TypeParameterSymbol>.Empty;
    private GenericTypeParameterBuilder[]? _methodTypeBuilders;

    public IILBuilderFactory ILBuilderFactory { get; } = ilBuilderFactory ?? typeGenerator.CodeGen.ILBuilderFactory;

    internal void SetLambdaClosure(LambdaClosure closure) => LambdaClosure = closure;

    public Compilation Compilation => TypeGenerator.Compilation;
    public TypeGenerator TypeGenerator { get; } = typeGenerator;
    public MethodSymbol MethodSymbol { get; } = methodSymbol;
    public MethodBase MethodBase { get; private set; } = null!;
    internal LambdaClosure? LambdaClosure { get; private set; }
    public bool IsEntryPointCandidate { get; private set; }
    internal bool HasEmittedBody { get; private set; }

    internal ImmutableArray<TypeParameterSymbol> LiftedLexicalParameters { get; private set; } = [];

    internal void DefineMethodBuilder()
    {
        var methodAttributes = MethodSymbol.GetAttributes();
        var parameters = MethodSymbol.Parameters;
        var closureType = MethodSymbol.IsStatic ? LambdaClosure?.TypeBuilder : null;
        var targetTypeBuilder = LambdaClosure?.TypeBuilder ?? TypeGenerator.TypeBuilder
            ?? throw new InvalidOperationException("Type builder must be defined before creating method builders.");
        var closureAliasParameters = LambdaClosure?.AliasTypeParameters ?? ImmutableArray<TypeParameterSymbol>.Empty;
        LiftedLexicalParameters = MethodTypeParameterEmission.LexicalParameters(TypeGenerator, MethodSymbol, closureAliasParameters);
        var closureAliasTypes = LambdaClosure?.AliasRuntimeTypes;

        if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
            TypeGenerator.CodeGen.RegisterGenericParameterAliases(closureAliasParameters, closureAliasTypes);

        try
        {
            var attributes = MethodDefinitionEmission.Attributes(TypeGenerator, MethodSymbol,
                targetTypeBuilder.IsInterface, LambdaClosure is not null, out _interfaceDeclarationOnly);

            var never = MethodSymbol.ReturnType.IsNever();
            if (MethodSymbol.MethodKind == MethodKind.StaticConstructor)
            {
                MethodBase = targetTypeBuilder.DefineTypeInitializer();
            }
            else if (MethodSymbol.MethodKind == MethodKind.Constructor)
            {
                var parameterTypes = MethodParameterEmission.Types(TypeGenerator, parameters, closureType);
                MethodBase = targetTypeBuilder.DefineConstructor(attributes, CallingConventions.Standard, parameterTypes);
            }
            else
            {
                var hasPInvokeSignature = MethodSymbol.IsExtern &&
                    PInvokeImport.Prepare(ref methodAttributes, MethodSymbol.IsGenericMethod);
                // Accessors and operators must retain the value type required by their CLI signature.
                var neverReturnsVoid = never &&
                    MethodSymbol.MethodKind is MethodKind.Function or MethodKind.Ordinary or MethodKind.ExplicitInterfaceImplementation;
                var emittedMethodName = MethodDefinitionEmission.MethodName(MethodSymbol);

                MethodBuilder methodBuilder;
                var sharedSignatureDefined = false;
                var extensionParameters = TypeGenerator.GetExtensionTypeParameters();
                // Generic declarations use the registration below before resolving their signatures;
                // their bodies can still use the shared target-neutral plan.
                if (!neverReturnsVoid && LambdaClosure is null && !MethodSymbol.IsExtern && !MethodSymbol.IsGenericMethod &&
                    MethodSymbol.MethodKind is (MethodKind.Ordinary or MethodKind.Function) &&
                    LiftedLexicalParameters.IsEmpty && extensionParameters.IsDefaultOrEmpty &&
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

                _methodTypeBuilders = MethodTypeParameterEmission.Define(methodBuilder, extensionParameters,
                    LiftedLexicalParameters, MethodSymbol, out _methodTypeParameters);
                try
                {
                    if (_methodTypeBuilders is not null)
                        TypeGenerator.CodeGen.RegisterGenericParameters(_methodTypeParameters, _methodTypeBuilders);

                    if (!sharedSignatureDefined)
                    {
                        var returnType = (MethodSymbol.ReturnType.SpecialType == SpecialType.System_Unit || neverReturnsVoid)
                            ? TypeSymbolExtensionsForCodeGen.GetClrType(Compilation.GetSpecialType(SpecialType.System_Void), TypeGenerator.CodeGen)
                            : ResolveClrType(MethodSymbol.ReturnType);

                        var parameterTypes = MethodParameterEmission.Types(TypeGenerator, parameters, closureType);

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
                    if (!_methodTypeParameters.IsDefaultOrEmpty)
                        TypeGenerator.CodeGen.UnregisterGenericParameters(_methodTypeParameters);
                }
            }

            if (never && MethodBase is MethodBuilder neverMethod)
                neverMethod.SetCustomAttribute(new CustomAttributeBuilder(
                    typeof(System.Diagnostics.CodeAnalysis.DoesNotReturnAttribute).GetConstructor(Type.EmptyTypes)!, []));

            ParameterMetadataEmission.DefineReturn(TypeGenerator.CodeGen, MethodBase, MethodSymbol);
        }
        finally
        {
            if (!closureAliasParameters.IsDefaultOrEmpty && closureAliasTypes is not null)
                TypeGenerator.CodeGen.UnregisterGenericParameters(closureAliasParameters);
        }

        _parameters = MethodParameterEmission.Define(TypeGenerator.CodeGen, MethodBase, parameters, closureType);

        Action<CustomAttributeBuilder> applyMethodAttribute = MethodBase switch
        {
            MethodBuilder methodBuilder => methodBuilder.SetCustomAttribute,
            ConstructorBuilder constructorBuilder => constructorBuilder.SetCustomAttribute,
            _ => throw new InvalidOperationException("Unexpected method base type for attribute emission.")
        };

        TypeGenerator.CodeGen.ApplyCustomAttributes(methodAttributes, applyMethodAttribute);
        TypeGenerator.ApplyExtensionMarkerNameAttribute(MethodSymbol, applyMethodAttribute);

        StateMachineMetadata.Apply(TypeGenerator.CodeGen, MethodSymbol, MethodBase);
        MethodDefinitionEmission.ApplyRuntimeAsyncFlag(Compilation, MethodSymbol, MethodBase);

        IsEntryPointCandidate = Compilation.IsEntryPointCandidate(MethodSymbol);
    }

    public ParameterBuilder GetParameterBuilder(ParameterSymbol parameterSymbol) => _parameters.Find(parameterSymbol);

    public void EmitBody() => EmitBodyCore(null, LambdaClosure);

    internal void EmitLambdaBody(BoundFunctionExpression lambda, LambdaClosure? closure) => EmitBodyCore(lambda, closure);

    private void EmitBodyCore(BoundFunctionExpression? lambda, LambdaClosure? closure)
    {
        if (HasEmittedBody)
            return;

        if (lambda is null && (_interfaceDeclarationOnly || MethodSymbol.IsAbstract || MethodSymbol.IsExtern))
        {
            HasEmittedBody = true;
            return;
        }

        var codeGen = TypeGenerator.CodeGen;
        if (_methodTypeBuilders is not null)
            codeGen.RegisterGenericParameters(_methodTypeParameters, _methodTypeBuilders);

        var aliases = closure?.AliasTypeParameters ?? ImmutableArray<TypeParameterSymbol>.Empty;
        var aliasTypes = closure?.AliasRuntimeTypes;
        var aliasesRegistered = false;
        try
        {
            if (!aliases.IsDefaultOrEmpty && aliasTypes is not null)
            {
                codeGen.RegisterGenericParameterAliases(aliases, aliasTypes);
                aliasesRegistered = true;
            }

            if (lambda is not null)
            {
                var body = RewriteLambdaBody(lambda, closure);
                new MethodBodyGenerator(this).EmitLambda(lambda, closure, body);
            }
            else
            {
                new MethodBodyGenerator(this).Emit();
            }
        }
        finally
        {
            if (aliasesRegistered)
                codeGen.UnregisterGenericParameters(aliases);
            if (!_methodTypeParameters.IsDefaultOrEmpty)
                codeGen.UnregisterGenericParameters(_methodTypeParameters);
        }
        HasEmittedBody = true;
    }

    private BoundBlockStatement? RewriteLambdaBody(BoundFunctionExpression lambda, LambdaClosure? closure)
    {
        if (lambda.Symbol is not SourceLambdaSymbol source)
            return null;
        if (source.IsIterator)
            return IteratorLowerer.Rewrite(source, ConvertToBlockStatement(source, lambda.Body), closure?.Symbol);
        if (!source.IsAsync || Compilation.IsRuntimeAsyncEnabled)
            return null;

        var rewritten = AsyncLowerer.Rewrite(source, ConvertToBlockStatement(source, lambda.Body), source.AsyncStateMachine, closure?.Symbol);
        if (rewritten.StateMachine is not { } machine)
            return rewritten.Body;

        var codeGen = TypeGenerator.CodeGen;
        if (codeGen.TryGetRuntimeTypeForSymbol(machine, out var runtimeType))
        {
            if (runtimeType is TypeBuilder builder)
                PrintDebug($"Async lambda state machine builder: {builder.FullName ?? builder.Name} (IsCreated={builder.IsCreated()})");
        }
        else
        {
            var generator = codeGen.GetOrCreateTypeGenerator(machine);
            generator.DefineTypeBuilder();
            generator.DefineMemberBuilders();
            generator.EmitMemberILBodies();
            generator.CreateType();
        }

        return rewritten.Body;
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
}
