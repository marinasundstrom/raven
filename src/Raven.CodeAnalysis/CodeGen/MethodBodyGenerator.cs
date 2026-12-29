using System;
using System.Collections.Generic;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal class MethodBodyGenerator
{
    private readonly Scope _scope;
    private HashSet<Symbol>? _hoistedSymbols;
    private Dictionary<LabelSymbol, ILLabel>? _labels;
    private Dictionary<LabelSymbol, Scope>? _labelScopes;
    private TypeSymbol? _effectiveReturnType;
    private ILLabel? _returnLabel;
    private IILocal? _returnValueLocal;
    private SequencePointSource? _pointSource;
    private SequencePointEmission? _sequencePoints;
    private SequencePointEmission SequencePoints => _sequencePoints ??= new(this);

    public MethodBodyGenerator(MethodGenerator methodGenerator)
    {
        MethodGenerator = methodGenerator;
        RootGenerator = new BaseGenerator(this);
        _scope = new Scope(RootGenerator);
        ILGenerator = methodGenerator.ILBuilderFactory.Create(methodGenerator);
    }

    public Compilation Compilation => MethodGenerator.Compilation;
    public MethodGenerator MethodGenerator { get; }
    public MethodSymbol MethodSymbol => MethodGenerator.MethodSymbol;
    public TypeBuilder TypeBuilder => MethodGenerator.TypeGenerator.TypeBuilder!;
    public MethodBase MethodBase => MethodGenerator.MethodBase;
    internal Generator RootGenerator { get; }
    public IILBuilder ILGenerator { get; }

    internal void EmitDebugNop()
    {
        if (Compilation.Options.OptimizationLevel == OptimizationLevel.Debug)
            ILGenerator.Emit(OpCodes.Nop);
    }

    /// <summary>The shared closure used by the outer method for reference-based local hoisting (null when not applicable).</summary>
    internal LambdaClosure? OuterMethodClosure { get; private set; }

    internal LambdaClosure? LambdaClosure { get; set; }

    /// <summary>The IL local that holds the shared outer-method closure instance.</summary>
    internal IILocal? OuterMethodClosureLocal { get; private set; }

    internal CapturedField? GetCapturedField(Symbol symbol) => ClosureStorage.Find(this, symbol);

    internal ILLabel GetOrCreateLabel(LabelSymbol labelSymbol)
    {
        _labels ??= new(ReferenceEqualityComparer.Instance);
        if (!_labels.TryGetValue(labelSymbol, out var label))
        {
            label = ILGenerator.DefineLabel();
            _labels[labelSymbol] = label;
        }

        return label;
    }

    internal ILLabel GetOrCreateReturnLabel()
    {
        return _returnLabel ??= ILGenerator.DefineLabel();
    }

    // Runtime-async generic tasks return their logical payload directly. Unit is
    // a stored generic payload here, unlike the void ABI of ordinary unit methods.
    internal bool RequiresUnitReturnValue => UnitReturn.IsGetter(MethodSymbol) ||
        Compilation.IsRuntimeAsyncEnabled &&
        MethodSymbol.IsAsync &&
        !AsyncReturnTypeUtilities.IsNonGenericTaskLike(MethodSymbol.ReturnType) &&
        GetEffectiveReturnTypeForEmission().SpecialType == SpecialType.System_Unit;

    internal IILocal EnsureReturnValueLocal()
    {
        if (_returnValueLocal is not null)
            return _returnValueLocal;

        var returnType = GetEffectiveReturnTypeForEmission();
        if (returnType.SpecialType == SpecialType.System_Void ||
            (returnType.SpecialType == SpecialType.System_Unit && !RequiresUnitReturnValue))
            throw new InvalidOperationException("Void-like methods do not require a return value local.");

        var clrType = TypeSymbolExtensionsForCodeGen.GetClrType(returnType, MethodGenerator.TypeGenerator.CodeGen);
        _returnValueLocal = ILGenerator.DeclareLocal(clrType);
        return _returnValueLocal;
    }

    internal ILLabel? ReturnLabel => _returnLabel;
    internal IILocal? ReturnValueLocal => _returnValueLocal;

    internal void RegisterLabelScope(LabelSymbol labelSymbol, Scope scope)
    {
        _labelScopes ??= new(ReferenceEqualityComparer.Instance);
        _labelScopes[labelSymbol] = scope;
    }

    internal Scope? GetLabelScope(LabelSymbol labelSymbol)
    {
        return _labelScopes is not null && _labelScopes.TryGetValue(labelSymbol, out var scope)
            ? scope
            : null;
    }

    internal void EmitSequencePoint(BoundStatement statement)
    {
        if (!MethodGenerator.TypeGenerator.CodeGen.HasDebugOutput)
            return;

        var syntax = (_pointSource ??= new(this)).Find(statement);
        if (syntax is null)
        {
            if (string.Equals(Environment.GetEnvironmentVariable("RAVEN_SEQ_LOG"), "1", StringComparison.Ordinal))
            {
                Console.Error.WriteLine(
                    $"[SEQ-MISSING] method={MethodSymbol.ContainingType?.Name}.{MethodSymbol.Name} statement={statement.GetType().Name}");
            }
            return;
        }

        SequencePoints.Emit(syntax);
    }

    internal void EmitSequencePoint(SyntaxNode syntax)
    {
        if (MethodGenerator.TypeGenerator.CodeGen.HasDebugOutput)
            SequencePoints.Emit(syntax);
    }

    internal bool TryEmitLoadClosure(LambdaClosure target) => ClosureStorage.TryLoad(this, target);

    internal void EmitLoadCaptureOwner(CapturedField capture) => ClosureStorage.LoadOwner(this, capture.Owner);

    internal void EmitLoadClosure() => ClosureStorage.LoadReceiver(this);

    public void Emit()
    {
        LambdaClosure = MethodGenerator.LambdaClosure;

        try
        {
            MethodBodyEmission.Emit(this, _scope);
        }
        finally
        {
            if (ILGenerator is ILabelTrackingILBuilder tracking)
                tracking.MarkAllLabels();
        }
    }

    internal void EmitLoweredBody(BoundBlockStatement body)
    {
        MethodLocalEmission.Declare(this, _scope, body);
        EmitMethodBlock(body);
    }

    public void EmitLambda(
        BoundFunctionExpression lambda,
        LambdaClosure? closure,
        BoundBlockStatement? rewrittenBody = null)
    {
        LambdaClosure = closure;
        FunctionBodyEmission.EmitLambda(this, lambda, rewrittenBody);
    }

    internal void DeclareLocals(Scope targetScope, IEnumerable<BoundStatement> statements)
        => MethodLocalEmission.Declare(this, targetScope, new BoundBlockStatement(statements));

    internal bool IsHoisted(LocalSymbol local) => _hoistedSymbols?.Contains(local) == true;

    internal IILocal RegisterSharedClosure(LambdaClosure closure, Type runtimeType, HashSet<Symbol> captures)
    {
        _hoistedSymbols = captures;
        OuterMethodClosure = closure;
        OuterMethodClosureLocal = ILGenerator.DeclareLocal(runtimeType);
        return OuterMethodClosureLocal;
    }

    internal void EmitMethodBlock(BoundBlockStatement block, bool includeImplicitReturn = true)
    {
        EmitMethodEntrySequencePointOnce();
        MethodBlockEmission.Emit(this, _scope, block, methodBody: true, includeImplicitReturn);
    }

    internal void EmitBoundBlock(BoundBlockStatement block)
    {
        MethodBlockEmission.Emit(this, _scope, block, methodBody: false, includeImplicitReturn: false);
    }

    internal void EmitMethodEntrySequencePointOnce()
    {
        if (MethodGenerator.TypeGenerator.CodeGen.HasDebugOutput && Compilation.Options.OptimizationLevel != OptimizationLevel.Release)
            SequencePoints.EmitEntry();
    }

    internal TypeSymbol GetEffectiveReturnTypeForEmission()
    {
        if (!Compilation.IsRuntimeAsyncEnabled || !MethodSymbol.IsAsync)
            return MethodSymbol.ReturnType;

        return _effectiveReturnType ??= AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, MethodSymbol.ReturnType)
            ?? MethodSymbol.ReturnType;
    }

    public Type ResolveClrType(TypeSymbol typeSymbol)
    {
        var mapped = StateMachineEmission.MapBodyType(typeSymbol, MethodSymbol.ContainingType, Compilation);
        return TypeSymbolExtensionsForCodeGen.GetClrType(mapped, MethodGenerator.TypeGenerator.CodeGen);
    }

    internal int GetParameterPosition(ParameterSymbol parameter)
    {
        var position = MethodGenerator.GetParameterBuilder(parameter).Position;
        return MethodSymbol.IsStatic ? position - 1 : position;
    }
}
