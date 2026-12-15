using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    protected override BoundStatement BindMacroStatement(FreestandingMacroExpressionSyntax macroExpression)
    {
        var expansion = GetFreestandingMacroExpansion(macroExpression);
        if (expansion?.Statement is not { } expansionStatement)
            return new BoundExpressionStatement(ErrorExpression(reason: BoundExpressionReason.NotFound));

        SemanticModel.RegisterMacroReplacementSyntaxTree(macroExpression, expansionStatement);
        var boundStatement = BindStatement(expansionStatement);
        CacheBoundNode(expansionStatement, boundStatement);
        return boundStatement;
    }

    protected override bool HasLockMethods => Compilation.GetLockMethods() is not null;

    protected override MethodSymbol? ResolveLocalFunction(FunctionStatementSyntax function)
        => (SemanticModel.GetBinder(function, this) as FunctionBinder)?.GetMethodSymbol();

    protected override SourceNamedTypeSymbol ResolveLocalType(TypeDeclarationStatementSyntax statement)
        => SemanticModel.EnsureLocalTypeDeclarationBound(statement.Declaration, this);

    protected override void ReportUnreachableStatements(SyntaxNode block)
    {
        if (!SemanticModel.IsCollectingBindingDiagnosticsForCurrentFlow)
            return;

        var controlFlow = block switch
        {
            BlockStatementSyntax statementBlock => SemanticModel.AnalyzeControlFlowInternal(new ControlFlowRegion(statementBlock), statementBlock, analyzeJumpPoints: false),
            BlockSyntax expressionBlock when expressionBlock.Statements.Count > 0 => SemanticModel.AnalyzeControlFlowInternal(expressionBlock, analyzeJumpPoints: false),
            _ => null
        };

        if (controlFlow is not { Succeeded: true })
            return;

        foreach (var statement in controlFlow.UnreachableStatements)
            _diagnostics.ReportUnreachableCodeDetected(statement.GetLocation());
    }

    private BoundStatement BindForStatement(ForStatementSyntax forStmt)
    {
        var semanticModel = SemanticModel;
        var loopBinder = semanticModel is null || forStmt.SyntaxTree is null
            ? this
            : semanticModel.GetBinder(forStmt, this) as BlockBinder ?? this;
        using var loopExecutionScope = EnterNestedBinderExecutionScope(loopBinder);
        return BindForLoop(forStmt, loopBinder);
    }

    protected override void ReportInvalidIterationTarget(TypeSymbol source, TypeSymbol target, Location location)
        => ReportCannotAssignFromTypeToType(source, target, location);

    protected override AttributeValidationServices AttributeServices => Compilation;

    protected override ForIterationInfo ClassifyForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax)
    {
        var collectionType = collection.Type;
        if (collectionType?.ContainsErrorType() == true)
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);

        if (collection is BoundRangeExpression range)
            return ClassifyRangeIteration(range, iterationSyntax);

        if (collectionType is ArrayTypeSymbol arrayType)
            return ForIterationInfo.ForArray(arrayType);

        if (Compilation.Options.RuntimeIterationContract is { } contract)
        {
            var reason = "missing collection type";
            if (collectionType is not null && TryClassifyTargetIteration(collectionType, contract, out var targetIteration, out reason))
                return targetIteration;
            _diagnostics.Report(Diagnostic.Create(s_invalidRuntimeIterationContract, iterationSyntax.GetLocation(),
                contract.IterableTypeName, reason));
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        if (collectionType is not null &&
            FindDotNetEnumerator(collectionType, asynchronous: false) is { } iteration)
        {
            return iteration;
        }

        var enumerableType = Compilation.GetSpecialType(SpecialType.System_Collections_IEnumerable);
        ReportCannotConvertFromTypeToType(
            collectionType ?? Compilation.ErrorTypeSymbol,
            enumerableType,
            iterationSyntax.GetLocation());

        return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
    }

    protected override ForIterationInfo ClassifyAwaitForIteration(BoundExpression collection, ExpressionSyntax iterationSyntax)
    {
        var collectionType = collection.Type;
        if (collectionType?.ContainsErrorType() == true)
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);

        if (Compilation.Options.RuntimeIterationContract is { Async: { } selected } contract)
        {
            var reason = "missing collection type";
            if (collectionType is not null && TryClassifyTargetIteration(collectionType, contract, out var targetIteration, out reason, async: true))
                return targetIteration;
            _diagnostics.Report(Diagnostic.Create(s_invalidRuntimeIterationContract, iterationSyntax.GetLocation(),
                selected.IterableTypeName, reason));
            return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        }

        if (collectionType is not null &&
            TryClassifyAwaitForEnumerator(collectionType, out var iteration))
        {
            return iteration;
        }

        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);
        var asyncEnumerableDefinition = Compilation.GetTypeByMetadataName("System.Collections.Generic.IAsyncEnumerable`1") as NamedTypeSymbol;
        var asyncEnumerableType = asyncEnumerableDefinition is not null
            ? (TypeSymbol)asyncEnumerableDefinition.Construct(objectType)
            : Compilation.ErrorTypeSymbol;

        ReportCannotConvertFromTypeToType(
            collectionType ?? Compilation.ErrorTypeSymbol,
            asyncEnumerableType,
            iterationSyntax.GetLocation());

        return ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
    }

    protected override bool TryClassifyAwaitForEnumerator(TypeSymbol collectionType, out ForIterationInfo iteration)
    {
        if (Compilation.Options.RuntimeIterationContract is { Async: not null } contract)
            return TryClassifyTargetIteration(collectionType, contract, out iteration, out _, async: true);
        if (FindDotNetEnumerator(collectionType, asynchronous: true) is { } result)
        {
            iteration = result;
            return true;
        }

        iteration = ForIterationInfo.ForNonGeneric(Compilation.ErrorTypeSymbol);
        return false;
    }
}
