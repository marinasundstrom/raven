using System;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : BoundTreeRewriter, ObjectCreationLoweringServices
{
    private static int s_lowererInstanceSeed;
    private readonly Symbol _containingSymbol;
    private readonly ILoweringTraceSink? _loweringTrace;
    private readonly int _lowererInstanceId;
    private int _labelCounter;
    private int _tempCounter;

    private Lowerer(Symbol containingSymbol, ILoweringTraceSink? loweringTrace)
    {
        _containingSymbol = containingSymbol;
        _loweringTrace = loweringTrace;
        _lowererInstanceId = Interlocked.Increment(ref s_lowererInstanceSeed);
    }

    public static BoundBlockStatement LowerBlock(Symbol containingSymbol, BoundBlockStatement block)
    {
        block = ConditionalCallRewriter.Rewrite(block);
        block = RewriteIteratorsIfNeeded(containingSymbol, block);

        // Promote implicit returns (last expression or if/else in a value-returning method)
        // before structural lowering so the lowered IL sees explicit BoundReturnStatements.
        block = RewriteImplicitReturnIfNeeded(containingSymbol, block);

        var lowerer = CreateLowerer(containingSymbol);
        var lowered = (BoundBlockStatement)lowerer.VisitStatement(block);
        if (lowerer.GetCompilation().Options.RuntimeDisposalContract is { UseExceptionHandling: false })
            lowered = (BoundBlockStatement)lowerer.RewriteScopeExitCleanup(lowered);
        return BoundTreeOptimizer.Optimize(containingSymbol, lowered);
    }

    private static BoundBlockStatement RewriteImplicitReturnIfNeeded(Symbol symbol, BoundBlockStatement body)
    {
        TypeSymbol? returnType = symbol switch
        {
            MethodSymbol m => m.ReturnType,
            _ => null
        };

        if (returnType is null)
            return body;

        if (symbol.ContainingAssembly is not SourceAssemblySymbol sourceAssembly)
            return body;

        var compilation = sourceAssembly.Compilation;
        var unitType = compilation.GetSpecialType(SpecialType.System_Unit);

        return ImplicitReturnRewriter.RewriteIfNeeded(returnType, unitType, body);
    }

    public static BoundStatement LowerStatement(Symbol containingSymbol, BoundStatement statement)
    {
        statement = ConditionalCallRewriter.Rewrite(statement);
        if (statement is BoundBlockStatement block)
            statement = RewriteIteratorsIfNeeded(containingSymbol, block);

        var lowerer = CreateLowerer(containingSymbol);
        var lowered = (BoundStatement)lowerer.VisitStatement(statement);
        if (lowerer.GetCompilation().Options.RuntimeDisposalContract is { UseExceptionHandling: false })
            lowered = (BoundStatement)lowerer.RewriteScopeExitCleanup(lowered);
        return BoundTreeOptimizer.Optimize(containingSymbol, lowered);
    }

    public static BoundExpression LowerExpression(Symbol containingSymbol, BoundExpression expression)
    {
        expression = ConditionalCallRewriter.Rewrite(expression);
        var lowerer = CreateLowerer(containingSymbol);
        var lowered = (BoundExpression)lowerer.VisitExpression(expression)!;
        if (lowerer.GetCompilation().Options.RuntimeDisposalContract is { UseExceptionHandling: false })
            lowered = (BoundExpression)lowerer.RewriteScopeExitCleanup(lowered);
        return BoundTreeOptimizer.Optimize(containingSymbol, lowered);
    }

    private static Lowerer CreateLowerer(Symbol containingSymbol)
    {
        var loweringTrace = TryGetLoweringTrace(containingSymbol);
        return new Lowerer(containingSymbol, loweringTrace);
    }

    private static ILoweringTraceSink? TryGetLoweringTrace(Symbol containingSymbol)
    {
        if (containingSymbol.ContainingAssembly is SourceAssemblySymbol sourceAssembly)
            return sourceAssembly.Compilation.LoweringTrace;

        return null;
    }

    private LabelSymbol CreateLabel(string prefix)
    {
        var name = $"{prefix}_{_lowererInstanceId}_{_labelCounter++}";
        var containingType = _containingSymbol.ContainingType as NamedTypeSymbol;
        var containingNamespace = _containingSymbol.ContainingNamespace;
        return new LabelSymbolImplementation(name, _containingSymbol, containingType, containingNamespace,
            [Location.None], Array.Empty<SyntaxReference>());
    }

    private SourceLocalSymbol CreateTempLocal(string nameHint, TypeSymbol type, bool isMutable)
    {
        var containingType = _containingSymbol.ContainingType as NamedTypeSymbol;
        var containingNamespace = _containingSymbol.ContainingNamespace;
        var name = $"<{nameHint}>__{_lowererInstanceId}_{_tempCounter++}";
        return new SourceLocalSymbol(name, type, isMutable, _containingSymbol, containingType, containingNamespace,
            [Location.None], Array.Empty<SyntaxReference>());
    }

    private static BoundStatement CreateLabelStatement(LabelSymbol label)
    {
        return new BoundLabeledStatement(label, new BoundBlockStatement(Array.Empty<BoundStatement>()));
    }

    private Compilation GetCompilation()
    {
        if (_containingSymbol.ContainingAssembly is SourceAssemblySymbol sourceAssembly)
            return sourceAssembly.Compilation;

        throw new InvalidOperationException("Lowering requires a source assembly containing symbol.");
    }

    private static BoundExpression ApplyConversionIfNeeded(BoundExpression expression, TypeSymbol targetType, Compilation compilation)
    {
        if (targetType is null)
            return expression;

        var sourceType = expression.Type ?? compilation.ErrorTypeSymbol;

        if (SymbolEqualityComparer.Default.Equals(sourceType, targetType))
            return expression;

        var conversion = compilation.ClassifyConversion(sourceType, targetType);
        if (!conversion.Exists || conversion.IsIdentity)
            return expression;

        return new BoundConversionExpression(expression, targetType, conversion);
    }

    public override BoundNode? VisitReturnStatement(BoundReturnStatement node)
    {
        var visited = (BoundReturnStatement?)base.VisitReturnStatement(node);
        if (visited is null)
            return null;

        if (_containingSymbol is not MethodSymbol containingMethod
            || visited.Expression is null
            || !TryGetAsyncStateMachine(containingMethod, out var stateMachine, out var moveNextMethod)
            || !SymbolEqualityComparer.Default.Equals(containingMethod, moveNextMethod))
        {
            return visited;
        }

        var compilation = GetCompilation();
        var builderMembers = stateMachine.GetBuilderMembers(containingMethod);
        var setResultStatement = CreateAsyncSetResultStatement(stateMachine, builderMembers, visited.Expression, compilation);
        if (setResultStatement is null)
            return visited;

        var statements = new BoundStatement[]
        {
            CreateAsyncStateAssignment(stateMachine, -2, compilation),
            setResultStatement,
            new BoundReturnStatement(null)
        };

        return new BoundBlockStatement(statements);
    }

    private static bool TryGetAsyncStateMachine(
        MethodSymbol containingMethod,
        out SynthesizedAsyncStateMachineTypeSymbol stateMachine,
        out MethodSymbol moveNextMethod)
    {
        stateMachine = null!;
        moveNextMethod = null!;

        if (containingMethod.ContainingType is SynthesizedAsyncStateMachineTypeSymbol direct)
        {
            stateMachine = direct;
            moveNextMethod = direct.MoveNextMethod;
            return true;
        }

        if (containingMethod.ContainingType is ConstructedNamedTypeSymbol constructed
            && constructed.ConstructedFrom is SynthesizedAsyncStateMachineTypeSymbol constructedStateMachine)
        {
            var constructedMembers = constructedStateMachine.GetConstructedMembers(containingMethod);
            stateMachine = constructedStateMachine;
            moveNextMethod = constructedMembers.MoveNext;
            return true;
        }

        return false;
    }

    private static BoundAssignmentStatement CreateAsyncStateAssignment(
        SynthesizedAsyncStateMachineTypeSymbol stateMachine,
        int state,
        Compilation compilation)
    {
        var literal = new BoundLiteralExpression(
            BoundLiteralExpressionKind.NumericLiteral,
            state,
            stateMachine.StateField.Type);

        var assignment = new BoundFieldAssignmentExpression(
            new BoundSelfExpression(stateMachine),
            stateMachine.StateField,
            literal,
            compilation.UnitTypeSymbol,
            requiresReceiverAddress: true);

        return new BoundAssignmentStatement(assignment);
    }

    private static BoundStatement? CreateAsyncSetResultStatement(
        SynthesizedAsyncStateMachineTypeSymbol stateMachine,
        SynthesizedAsyncStateMachineTypeSymbol.BuilderMembers builderMembers,
        BoundExpression expression,
        Compilation compilation)
    {
        var setResultMethod = builderMembers.SetResult;
        if (setResultMethod is null)
            return null;

        BoundExpression? argument = expression;
        if (setResultMethod.Parameters.Length == 1)
        {
            if (argument is BoundUnitExpression)
                argument = null;

            argument ??= CreateDefaultValueExpression(setResultMethod.Parameters[0].Type);
            if (argument is null)
                return null;

            argument = ApplyConversionIfNeeded(argument, setResultMethod.Parameters[0].Type, compilation);
        }
        else if (setResultMethod.Parameters.Length != 0)
        {
            return null;
        }
        else if (argument is not BoundUnitExpression)
        {
            return null;
        }

        var receiver = new BoundMemberAccessExpression(new BoundSelfExpression(stateMachine), builderMembers.BuilderField);
        var invocation = setResultMethod.Parameters.Length == 1
            ? new BoundInvocationExpression(setResultMethod, new[] { argument! }, receiver, requiresReceiverAddress: true)
            : new BoundInvocationExpression(setResultMethod, Array.Empty<BoundExpression>(), receiver, requiresReceiverAddress: true);
        return new BoundExpressionStatement(invocation);
    }

    private static BoundExpression? CreateDefaultValueExpression(TypeSymbol type)
    {
        if (type.SpecialType == SpecialType.System_Void)
            return null;

        if (type.IsReferenceType)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null!, type);

        if (type.SpecialType == SpecialType.System_Boolean)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.FalseLiteral, false, type);

        if (type.SpecialType == SpecialType.System_Int32)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0, type);

        if (type.SpecialType == SpecialType.System_Double)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0d, type);

        if (type.SpecialType == SpecialType.System_Single)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0f, type);

        if (type.SpecialType == SpecialType.System_Int64)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0L, type);

        if (type.SpecialType == SpecialType.System_Decimal)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0m, type);

        if (type.SpecialType == SpecialType.System_Int16)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, (short)0, type);

        if (type.SpecialType == SpecialType.System_Byte)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, (byte)0, type);

        if (type.SpecialType == SpecialType.System_UInt16)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, (ushort)0, type);

        if (type.SpecialType == SpecialType.System_UInt32)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0u, type);

        if (type.SpecialType == SpecialType.System_UInt64)
            return new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 0ul, type);

        return null;
    }

    private ObjectCreationLowering ObjectCreation => new(this, this, GetCompilation());

    public override BoundExpression? VisitObjectCreationExpression(BoundObjectCreationExpression node) =>
        ObjectCreation.Lower(node);

    LocalSymbol ObjectCreationLoweringServices.Temporary(string name, TypeSymbol type, bool mutable) =>
        CreateTempLocal(name, type, mutable);

    BoundExpression ObjectCreationLoweringServices.ConvertValue(BoundExpression value, TypeSymbol type) =>
        ApplyConversionIfNeeded(value, type, GetCompilation());

    TypeSymbol ObjectCreationLoweringServices.UnitType => GetCompilation().UnitTypeSymbol;

    private static TypeSymbol GetMemberType(Symbol member, Compilation compilation)
    {
        return member switch
        {
            PropertySymbol p => p.Type,
            FieldSymbol f => f.Type,
            _ => compilation.ErrorTypeSymbol
        };
    }
}
