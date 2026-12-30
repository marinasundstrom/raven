using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    protected override BoundStatement BindMacroStatement(FreestandingMacroExpressionSyntax syntax)
        => FreestandingMacroBinding.Statement(this, syntax);

    protected override bool HasLockMethods => Compilation.GetLockMethods() is not null;

    protected override MethodSymbol? ResolveLocalFunction(FunctionStatementSyntax function)
        => (RequiredSemanticModel.GetBinder(function, this) as FunctionBinder)?.GetMethodSymbol();

    protected override SourceNamedTypeSymbol ResolveLocalType(TypeDeclarationStatementSyntax statement)
        => RequiredSemanticModel.EnsureLocalTypeDeclarationBound(statement.Declaration, this);

    protected override void ReportUnreachableStatements(SyntaxNode block)
    {
        if (!RequiredSemanticModel.IsCollectingBindingDiagnosticsForCurrentFlow)
            return;

        var controlFlow = block switch
        {
            BlockStatementSyntax statementBlock => RequiredSemanticModel.AnalyzeControlFlowInternal(new ControlFlowRegion(statementBlock), statementBlock, analyzeJumpPoints: false),
            BlockSyntax expressionBlock when expressionBlock.Statements.Count > 0 => RequiredSemanticModel.AnalyzeControlFlowInternal(expressionBlock, analyzeJumpPoints: false),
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
