using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.CodeGen;

internal class MethodBodyGenerator
{
    private TypeBuilder _typeBuilder;
    private MethodBase _methodBase;
    private Compilation _compilation;
    private MethodSymbol _methodSymbol;
    // Shared closure for the outer method when it contains lambdas that capture locals.
    // Both the outer method and its lambdas access captured locals through this shared
    // instance, giving C#-style reference-based capture semantics.
    private TypeGenerator.LambdaClosure? _outerMethodClosure;
    private IILocal? _outerMethodClosureLocal;
    private HashSet<Symbol>? _hoistedSymbols;
    private readonly Dictionary<LabelSymbol, ILLabel> _labels = new(ReferenceEqualityComparer.Instance);
    private readonly Dictionary<LabelSymbol, Scope> _labelScopes = new(ReferenceEqualityComparer.Instance);
    private ILLabel? _returnLabel;
    private IILocal? _returnValueLocal;
    private SequencePointSource? _pointSource;
    private SequencePointEmission? _sequencePoints;
    private SequencePointEmission SequencePoints => _sequencePoints ??= new(this);

    public MethodBodyGenerator(MethodGenerator methodGenerator)
    {
        MethodGenerator = methodGenerator;
    }

    public Compilation Compilation => _compilation ??= MethodGenerator.Compilation;
    public MethodGenerator MethodGenerator { get; }
    public MethodSymbol MethodSymbol => _methodSymbol ??= MethodGenerator.MethodSymbol;
    public TypeBuilder TypeBuilder => _typeBuilder ??= MethodGenerator.TypeGenerator.TypeBuilder!;
    public MethodBase MethodBase => _methodBase ??= MethodGenerator.MethodBase;

    private BaseGenerator baseGenerator;
    internal Generator RootGenerator => baseGenerator;
    private Scope scope;

    public IILBuilder ILGenerator { get; private set; }

    internal void EmitDebugNop()
    {
        if (Compilation.Options.OptimizationLevel == OptimizationLevel.Debug)
            ILGenerator.Emit(OpCodes.Nop);
    }

    /// <summary>The shared closure used by the outer method for reference-based local hoisting (null when not applicable).</summary>
    internal TypeGenerator.LambdaClosure? OuterMethodClosure => _outerMethodClosure;

    internal TypeGenerator.LambdaClosure? LambdaClosure { get; set; }

    /// <summary>The IL local that holds the shared outer-method closure instance.</summary>
    internal IILocal? OuterMethodClosureLocal => _outerMethodClosureLocal;

    internal CapturedField? GetCapturedField(Symbol symbol) => ClosureStorage.Find(this, symbol);

    internal ILLabel GetOrCreateLabel(LabelSymbol labelSymbol)
    {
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
    internal bool RequiresUnitReturnValue => Compilation.IsRuntimeAsyncEnabled &&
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
        _labelScopes[labelSymbol] = scope;
    }

    internal Scope? GetLabelScope(LabelSymbol labelSymbol)
    {
        return _labelScopes.TryGetValue(labelSymbol, out var scope)
            ? scope
            : null;
    }

    internal void EmitSequencePoint(BoundStatement statement)
    {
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

        EmitSequencePoint(syntax);
    }

    internal void EmitSequencePoint(SyntaxNode syntax) => SequencePoints.Emit(syntax);

    internal bool TryEmitLoadClosure(TypeGenerator.LambdaClosure target) => ClosureStorage.TryLoad(this, target);

    internal void EmitLoadCaptureOwner(CapturedField capture) => ClosureStorage.LoadOwner(this, capture.Owner);

    internal void EmitLoadClosure() => ClosureStorage.LoadReceiver(this);

    private void InitializeEmission(TypeGenerator.LambdaClosure? closure)
    {
        baseGenerator = new BaseGenerator(this);
        scope = new Scope(baseGenerator);
        LambdaClosure = closure;
        ILGenerator = MethodGenerator.ILBuilderFactory.Create(MethodGenerator);
    }

    public void Emit()
    {
        InitializeEmission(MethodGenerator.LambdaClosure);

        try
        {
            EmitCore();
        }
        finally
        {
            if (ILGenerator is ILabelTrackingILBuilder tracking)
                tracking.MarkAllLabels();
        }
    }

    private void EmitCore()
    {

        if (MethodSymbol is SynthesizedMainMethodSymbol mainSymbol && mainSymbol.AsyncImplementation is { } asyncImplementation)
        {
            EntryPointEmission.Emit(this, asyncImplementation);
            return;
        }

        if (MethodSymbol is SynthesizedEntryPointBridgeMethodSymbol bridgeMethod)
        {
            EntryPointEmission.Emit(this, bridgeMethod.AsyncImplementation);
            return;
        }

        if (MethodSymbol.ContainingType is SynthesizedAsyncStateMachineTypeSymbol asyncStateMachine)
        {
            StateMachineEmission.EmitAsync(this, asyncStateMachine);
            return;
        }

        if (MethodSymbol.ContainingType is SynthesizedIteratorTypeSymbol iteratorType)
        {
            StateMachineEmission.EmitIterator(this, iteratorType);
            return;
        }

        if (Compilation.TryGetSynthesizedMethodBody(MethodSymbol, BoundTreeView.Lowered, out var synthesizedBody) &&
            synthesizedBody is not null)
        {
            if (MethodSymbol.MethodKind == MethodKind.Constructor)
                ConstructorEmission.EmitSynthesizedPrelude(this);

            EmitLoweredBody(synthesizedBody);
            return;
        }

        var syntaxReference = MethodSymbol.DeclaringSyntaxReferences.FirstOrDefault();
        if (syntaxReference is null)
        {
            ILGenerator.Emit(OpCodes.Ret);
            return;
        }

        var syntax = syntaxReference.GetSyntax();

        var semanticModel = Compilation.GetSemanticModel(syntax.SyntaxTree);

        var boundBody = FunctionBodyEmission.GetBlock(MethodSymbol, semanticModel, syntax, out var expressionBodySyntax);
        var expressionBody = expressionBodySyntax is null ? null :
            semanticModel.GetBoundNode(expressionBodySyntax, BoundTreeView.Lowered) as BoundExpression;

        // Emit an initial visible point for all source-backed members so debugger
        // step-in can consistently land inside the member body.
        EmitMethodEntrySequencePointOnce();

        // Declaring locals can publish self into a shared closure. Initialize the
        // receiver first so field stores and the base call use the actual argument.
        if (syntax is BaseConstructorDeclarationSyntax or ParameterlessConstructorDeclarationSyntax or InitializerBlockDeclarationSyntax)
            ConstructorEmission.EmitInitializers(this);

        if (boundBody != null)
            DeclareLocals(boundBody);

        switch (syntax)
        {
            case CompilationUnitSyntax compilationUnit:
                if (MethodSymbol is SourceMethodSymbol &&
                    semanticModel.GetBoundNode(compilationUnit, BoundTreeView.Lowered) is BoundBlockStatement topLevelBody)
                {
                    EmitLoweredBody(topLevelBody);
                    break;
                }

                if (MethodSymbol is SourceMethodSymbol sourceTopLevelMethod &&
                    sourceTopLevelMethod.IsAsync &&
                    semanticModel.GetBoundNode(compilationUnit, BoundTreeView.Original) is BoundBlockStatement originalTopLevelBody)
                {
                    var loweredTopLevelBody = AsyncLowerer.ShouldRewrite(sourceTopLevelMethod, originalTopLevelBody)
                        ? AsyncLowerer.Rewrite(sourceTopLevelMethod, originalTopLevelBody)
                        : originalTopLevelBody;

                    EmitLoweredBody(loweredTopLevelBody);
                    break;
                }

                if (MethodSymbol is SourceMethodSymbol asyncTopLevelMethod &&
                    asyncTopLevelMethod.IsAsync)
                {
                    var topLevelStatements = GetTopLevelStatements(compilationUnit).ToArray();
                    var boundStatements = new List<BoundStatement>(topLevelStatements.Length);
                    var localsToDispose = ImmutableArray.CreateBuilder<LocalSymbol>();

                    foreach (var statementSyntax in topLevelStatements)
                    {
                        if (semanticModel.GetBoundNode(statementSyntax, BoundTreeView.Original) is BoundStatement boundStatement)
                            boundStatements.Add(boundStatement);

                        if (statementSyntax is UseDeclarationStatementSyntax useDeclarationStatement)
                        {
                            foreach (var declarator in useDeclarationStatement.Declaration.Declarators)
                            {
                                if (GetDeclaredSymbol<LocalSymbol>(declarator) is { } localSymbol)
                                    localsToDispose.Add(localSymbol);
                            }
                        }
                    }

                    var synthesizedBlock = new BoundBlockStatement(boundStatements, localsToDispose.ToImmutable());
                    var loweredTopLevelBody = AsyncLowerer.ShouldRewrite(asyncTopLevelMethod, synthesizedBlock)
                        ? AsyncLowerer.Rewrite(asyncTopLevelMethod, synthesizedBlock)
                        : synthesizedBlock;

                    EmitLoweredBody(loweredTopLevelBody);
                    break;
                }

                foreach (var localDeclStmt in syntax.DescendantNodes()
                    .OfType<LocalDeclarationStatementSyntax>())
                {
                    foreach (var localDeclarator in localDeclStmt.Declaration.Declarators)
                    {
                        var localSymbol = GetDeclaredSymbol<LocalSymbol>(localDeclarator);
                        if (localSymbol?.Type is null)
                            continue;

                        var clrType = ResolveClrType(localSymbol.Type);
                        var builder = ILGenerator.DeclareLocal(clrType);
                        builder.SetLocalSymInfo(localSymbol.Name);

                        scope.AddLocal(localSymbol, builder);
                    }
                }

                var topLevelDisposables = ImmutableArray.CreateBuilder<LocalSymbol>();

                foreach (var usingDeclStmt in syntax.DescendantNodes()
                    .OfType<UseDeclarationStatementSyntax>())
                {
                    foreach (var localDeclarator in usingDeclStmt.Declaration.Declarators)
                    {
                        var localSymbol = GetDeclaredSymbol<LocalSymbol>(localDeclarator);
                        if (localSymbol?.Type is null)
                            continue;

                        var clrType = ResolveClrType(localSymbol.Type);
                        var builder = ILGenerator.DeclareLocal(clrType);
                        builder.SetLocalSymInfo(localSymbol.Name);

                        scope.AddLocal(localSymbol, builder);

                        if (usingDeclStmt.Parent is GlobalStatementSyntax)
                            topLevelDisposables.Add(localSymbol);
                    }
                }

                foreach (var localFunction in compilationUnit.DescendantNodes().OfType<FunctionStatementSyntax>())
                    FunctionBodyEmission.DefineLocalFunction(this, semanticModel, localFunction);

                var statements = GetTopLevelStatements(compilationUnit);
                MethodBlockEmission.EmitTopLevel(this, scope, semanticModel, statements, topLevelDisposables.ToImmutable());
                break;

            case FunctionStatementSyntax:
            case MethodDeclarationSyntax:
            case PropertyDeclarationSyntax:
            case IndexerDeclarationSyntax:
            case OperatorDeclarationSyntax:
            case ConversionOperatorDeclarationSyntax:
                if (boundBody != null)
                    EmitMethodBlock(boundBody);
                else if (expressionBody is not null)
                {
                    if (expressionBodySyntax is not null)
                        EmitSequencePoint(expressionBodySyntax);

                    FunctionBodyEmission.EmitExpression(this, expressionBody);
                }
                else
                {
                    ILGenerator.Emit(OpCodes.Ret);
                }
                break;

            case BaseConstructorDeclarationSyntax:
                if (MethodSymbol is not SourceMethodSymbol { DelegatesToSameTypeConstructor: true } delegating ||
                    delegating.ConstructorInitializer!.Constructor.OriginalDefinition?.UnderlyingSymbol is SynthesizedDefaultValueTypeConstructorSymbol)
                {
                    ConstructorEmission.EmitDeclaredBlocks(this, semanticModel, syntax);
                }

                if (boundBody != null)
                    EmitMethodBlock(boundBody, includeImplicitReturn: false);
                else if (expressionBody is not null)
                {
                    if (expressionBodySyntax is not null)
                        EmitSequencePoint(expressionBodySyntax);

                    FunctionBodyEmission.EmitExpression(this, expressionBody, includeReturn: false);
                }

                ILGenerator.Emit(OpCodes.Ret);
                break;

            case ParameterlessConstructorDeclarationSyntax:
            case InitializerBlockDeclarationSyntax:
                ConstructorEmission.EmitDeclaredBlocks(this, semanticModel, syntax);

                ILGenerator.Emit(OpCodes.Ret);
                break;

            case FinallyDeclarationSyntax:
                if (boundBody != null)
                    EmitMethodBlock(boundBody);
                else
                    ILGenerator.Emit(OpCodes.Ret);
                break;

            case AccessorDeclarationSyntax accessorDeclaration:
                {
                    if (boundBody != null)
                    {
                        EmitMethodBlock(boundBody);
                    }
                    else if (expressionBody is not null)
                    {
                        if (expressionBodySyntax is not null)
                            EmitSequencePoint(expressionBodySyntax);

                        if (MethodSymbol.MethodKind == MethodKind.PropertyGet)
                        {
                            FunctionBodyEmission.EmitExpression(this, expressionBody, includeReturn: false);
                        }
                        else
                        {
                            if (expressionBody is BoundAssignmentExpression assignment)
                            {
                                var stmt = new BoundAssignmentStatement(assignment);
                                new StatementGenerator(baseGenerator, stmt).Emit();
                            }
                            else
                            {
                                var stmt = new BoundExpressionStatement(expressionBody);
                                new StatementGenerator(baseGenerator, stmt).Emit();
                            }
                        }

                        ILGenerator.Emit(OpCodes.Ret);
                    }
                    else
                    {
                        EventAccessorEmission.EmitOrReturn(this);
                    }
                    break;
                }

            case DelegateDeclarationSyntax:
                {
                    ILGenerator.Emit(OpCodes.Ret);
                }
                break;

            case EventDeclarationSyntax:
                EventAccessorEmission.EmitOrReturn(this);
                break;

            case ClassDeclarationSyntax:
            case RecordDeclarationSyntax:
            case StructDeclarationSyntax:
                ConstructorEmission.EmitInitializers(this);
                ConstructorEmission.EmitDeclaredBlocks(this, semanticModel, syntax);

                ILGenerator.Emit(OpCodes.Ret);
                break;

            default:
                throw new InvalidOperationException($"Unsupported syntax node in MethodBodyGenerator: {syntax.GetType().Name}");
        }
    }

    internal void EmitLoweredBody(BoundBlockStatement body)
    {
        DeclareLocals(body);
        EmitMethodBlock(body);
    }

    public void EmitLambda(
        BoundFunctionExpression lambda,
        TypeGenerator.LambdaClosure? closure,
        BoundBlockStatement? rewrittenBody = null)
    {
        InitializeEmission(closure);
        FunctionBodyEmission.EmitLambda(this, lambda, rewrittenBody);
    }

    private void DeclareLocals(BoundBlockStatement block)
    {
        DeclareLocals(scope, block);
    }

    internal void DeclareLocals(Scope targetScope, IEnumerable<BoundStatement> statements)
    {
        var block = new BoundBlockStatement(statements);
        DeclareLocals(targetScope, block);
    }

    private void DeclareLocals(Scope targetScope, BoundBlockStatement block)
        => MethodLocalEmission.Declare(this, targetScope, block);

    internal bool IsHoisted(LocalSymbol local) => _hoistedSymbols?.Contains(local) == true;

    internal IILocal RegisterSharedClosure(TypeGenerator.LambdaClosure closure, Type runtimeType, HashSet<Symbol> captures)
    {
        _hoistedSymbols = captures;
        _outerMethodClosure = closure;
        _outerMethodClosureLocal = ILGenerator.DeclareLocal(runtimeType);
        return _outerMethodClosureLocal;
    }

    private void EmitMethodBlock(BoundBlockStatement block, bool includeImplicitReturn = true)
    {
        EmitMethodEntrySequencePointOnce();
        MethodBlockEmission.Emit(this, scope, block, methodBody: true, includeImplicitReturn);
    }

    internal void EmitBoundBlock(BoundBlockStatement block)
    {
        MethodBlockEmission.Emit(this, scope, block, methodBody: false, includeImplicitReturn: false);
    }

    private void EmitMethodEntrySequencePointOnce()
    {
        if (Compilation.Options.OptimizationLevel != OptimizationLevel.Release)
            SequencePoints.EmitEntry();
    }

    internal TypeSymbol GetEffectiveReturnTypeForEmission()
    {
        if (!Compilation.IsRuntimeAsyncEnabled || !MethodSymbol.IsAsync)
            return MethodSymbol.ReturnType;

        return AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, MethodSymbol.ReturnType)
            ?? MethodSymbol.ReturnType;
    }

    protected SymbolInfo GetSymbolInfo(SyntaxNode syntaxNode)
    {
        return Compilation
                        .GetSemanticModel(syntaxNode.SyntaxTree)
                        .GetSymbolInfo(syntaxNode);
    }

    protected TNode? GetDeclaredSymbol<TNode>(SyntaxNode syntaxNode)
        where TNode : class, Symbol
    {
        return Compilation
                        .GetSemanticModel(syntaxNode.SyntaxTree)
                        .GetDeclaredSymbol(syntaxNode) as TNode;
    }

    public Type ResolveClrType(TypeSymbol typeSymbol)
    {
        var mapped = StateMachineEmission.MapBodyType(typeSymbol, MethodSymbol.ContainingType, Compilation);
        return TypeSymbolExtensionsForCodeGen.GetClrType(mapped, MethodGenerator.TypeGenerator.CodeGen);
    }

    internal static IEnumerable<StatementSyntax> GetTopLevelStatements(CompilationUnitSyntax compilationUnit)
    {
        foreach (var member in compilationUnit.Members)
        {
            switch (member)
            {
                case GlobalStatementSyntax global when global.Statement is not FunctionStatementSyntax:
                    yield return global.Statement;
                    break;
                case FileScopedNamespaceDeclarationSyntax fileScoped:
                    foreach (var nestedGlobal in fileScoped.Members.OfType<GlobalStatementSyntax>()
                                 .Where(static global => global.Statement is not FunctionStatementSyntax))
                        yield return nestedGlobal.Statement;
                    break;
            }
        }
    }

    internal int GetParameterPosition(ParameterSymbol parameter)
    {
        var position = MethodGenerator.GetParameterBuilder(parameter).Position;
        return MethodSymbol.IsStatic ? position - 1 : position;
    }
}
