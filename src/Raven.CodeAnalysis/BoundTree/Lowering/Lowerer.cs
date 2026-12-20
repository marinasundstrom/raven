using System;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed partial class Lowerer : BoundTreeRewriter, ObjectCreationLoweringServices
{
    private static int s_lowererInstanceSeed;
    private readonly Symbol _containingSymbol;
    private readonly LoweringContext _context;
    private readonly ILoweringTraceSink? _loweringTrace;
    private readonly int _lowererInstanceId;
    private int _labelCounter;
    private int _tempCounter;

    internal Lowerer(Symbol containingSymbol, LoweringContext context, ILoweringTraceSink? loweringTrace)
    {
        _containingSymbol = containingSymbol;
        _context = context;
        _loweringTrace = loweringTrace;
        _lowererInstanceId = Interlocked.Increment(ref s_lowererInstanceSeed);
    }

    public static BoundBlockStatement LowerBlock(Symbol containingSymbol, BoundBlockStatement block)
    {
        block = ConditionalCallRewriter.Rewrite(block);
        block = RewriteIteratorsIfNeeded(containingSymbol, block);

        var lowerer = CreateLowerer(containingSymbol);
        // Promote implicit returns before structural lowering changes the final statement.
        if (containingSymbol is MethodSymbol { ReturnType: { } returnType })
            block = ImplicitReturnRewriter.RewriteIfNeeded(returnType, lowerer._context.UnitTypeSymbol, block);

        return lowerer.Finish((BoundBlockStatement)lowerer.VisitStatement(block));
    }

    public static BoundStatement LowerStatement(Symbol containingSymbol, BoundStatement statement)
    {
        statement = ConditionalCallRewriter.Rewrite(statement);
        if (statement is BoundBlockStatement block)
            statement = RewriteIteratorsIfNeeded(containingSymbol, block);

        var lowerer = CreateLowerer(containingSymbol);
        return lowerer.Finish(lowerer.VisitStatement(statement));
    }

    public static BoundExpression LowerExpression(Symbol containingSymbol, BoundExpression expression)
    {
        expression = ConditionalCallRewriter.Rewrite(expression);
        var lowerer = CreateLowerer(containingSymbol);
        return lowerer.Finish(lowerer.VisitExpression(expression)!);
    }

    private T Finish<T>(T lowered) where T : BoundNode
    {
        if (_context.DisposalContract is { UseExceptionHandling: false })
            lowered = (T)RewriteScopeExitCleanup(lowered);
        return BoundTreeOptimizer.Optimize(_containingSymbol, lowered);
    }

    private static Lowerer CreateLowerer(Symbol containingSymbol)
    {
        if (containingSymbol.ContainingAssembly is not SourceAssemblySymbol { Services: LoweringContext context })
            throw new InvalidOperationException("Lowering requires a source assembly containing symbol.");

        return new Lowerer(containingSymbol, context, context.LoweringTrace);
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

    private static BoundExpression ApplyConversionIfNeeded(BoundExpression expression, TypeSymbol? targetType, BinaryOperatorServices compilation)
    {
        if (targetType is null)
            return expression;

        var sourceType = expression.Type ?? compilation.ErrorTypeSymbol;

        if (SymbolEqualityComparer.Default.Equals(sourceType, targetType))
            return expression;

        var conversion = compilation.ClassifyConversion(sourceType, targetType, includeUserDefined: true);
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
            || GetMoveNextMachine(containingMethod) is not { } stateMachine)
        {
            return visited;
        }

        var builderMembers = stateMachine.GetBuilderMembers(containingMethod);
        var method = builderMembers.SetResult;
        var argument = visited.Expression is BoundUnitExpression ? null : visited.Expression;
        if (argument is not null && method is { Parameters.Length: 1 })
            argument = ApplyConversionIfNeeded(argument, method.Parameters[0].Type, _context.Operators);

        var setResultStatement = AsyncCompletionLowering.SetResult(stateMachine, builderMembers.BuilderField, method, argument);
        if (setResultStatement is null)
            return visited;

        var statements = new BoundStatement[]
        {
            AsyncCompletionLowering.AssignState(stateMachine, stateMachine.StateField, -2, _context.UnitTypeSymbol),
            setResultStatement,
            new BoundReturnStatement(null)
        };

        return new BoundBlockStatement(statements);
    }

    private static SynthesizedAsyncStateMachineTypeSymbol? GetMoveNextMachine(MethodSymbol method)
    {
        var comparer = SymbolEqualityComparer.Default;
        return method.ContainingType switch
        {
            SynthesizedAsyncStateMachineTypeSymbol direct when comparer.Equals(method, direct.MoveNextMethod) => direct,
            ConstructedNamedTypeSymbol { ConstructedFrom: SynthesizedAsyncStateMachineTypeSymbol machine }
                when comparer.Equals(method, machine.GetConstructedMembers(method).MoveNext) => machine,
            _ => null
        };
    }

    private ObjectCreationLowering ObjectCreation => new(this, this, _context.Operators);

    public override BoundExpression? VisitObjectCreationExpression(BoundObjectCreationExpression node) =>
        ObjectCreation.Lower(node);

    LocalSymbol ObjectCreationLoweringServices.Temporary(string name, TypeSymbol type, bool mutable) =>
        CreateTempLocal(name, type, mutable);

    BoundExpression ObjectCreationLoweringServices.ConvertValue(BoundExpression value, TypeSymbol type) =>
        ApplyConversionIfNeeded(value, type, _context.Operators);

    TypeSymbol ObjectCreationLoweringServices.UnitType => _context.UnitTypeSymbol;
}
