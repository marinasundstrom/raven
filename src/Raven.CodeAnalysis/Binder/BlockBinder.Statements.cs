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

    protected override BoundStatement BindForStatement(ForStatementSyntax forStmt)
    {
        var semanticModel = SemanticModel;
        var loopBinder = semanticModel is null || forStmt.SyntaxTree is null
            ? this
            : semanticModel.GetBinder(forStmt, this) as BlockBinder ?? this;
        using var loopExecutionScope = EnterNestedBinderExecutionScope(loopBinder);
        return BindForLoop(forStmt, loopBinder);
    }

    protected override AttributeValidationServices AttributeServices => Compilation;
}
