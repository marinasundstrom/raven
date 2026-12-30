using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class DisposableObjectAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9033";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Disposable object is not disposed",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Disposable value is not disposed before leaving scope.",
        category: "Usage",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override ImmutableArray<DiagnosticDescriptor> SupportedDiagnostics => [Descriptor];

    public override void Initialize(AnalysisContext context)
    {
        context.RegisterSyntaxNodeAction(AnalyzeBlock, SyntaxKind.BlockStatement);
        context.RegisterSyntaxNodeAction(AnalyzeCompilationUnit, SyntaxKind.CompilationUnit);
    }

    private static void AnalyzeBlock(SyntaxNodeAnalysisContext context)
    {
        if (context.Node is BlockStatementSyntax block)
            AnalyzeStatements(block.Statements, context);
    }

    private static void AnalyzeCompilationUnit(SyntaxNodeAnalysisContext context)
    {
        if (context.Node is not CompilationUnitSyntax compilationUnit)
            return;

        AnalyzeStatements(compilationUnit.Members.OfType<GlobalStatementSyntax>()
            .Select(static global => global.Statement), context);
    }

    private static void AnalyzeStatements(
        IEnumerable<StatementSyntax> statements,
        SyntaxNodeAnalysisContext context)
    {
        var tracked = new Dictionary<LocalSymbol, Location>(SymbolEqualityComparer.Default);

        foreach (var statement in statements)
        {
            context.CancellationToken.ThrowIfCancellationRequested();

            ApplyStatementEffects(statement, context, tracked);
        }

        ReportAndClear(context, tracked);
    }

    private static void ApplyStatementEffects(
        StatementSyntax statement,
        SyntaxNodeAnalysisContext context,
        Dictionary<LocalSymbol, Location> tracked)
    {
        switch (statement)
        {
            case LocalDeclarationStatementSyntax localDeclaration:
                TrackDeclaration(localDeclaration.Declaration, isUseDeclaration: false, context, tracked);
                break;

            case UseDeclarationStatementSyntax useDeclaration:
                TrackDeclaration(useDeclaration.Declaration, isUseDeclaration: true, context, tracked);
                ApplyStatementEffects(useDeclaration.InBlockClause?.Block, context, tracked);
                break;

            case AssignmentStatementSyntax assignment:
                TrackAssignment(assignment, context, tracked);
                break;

            case ExpressionStatementSyntax expressionStatement:
                TrackExpressionStatement(expressionStatement, context, tracked);
                break;

            case ReturnStatementSyntax returnStatement:
                ApplyReturnStatement(returnStatement, context, tracked);
                break;

            case ThrowStatementSyntax:
                ReportAndClear(context, tracked);
                break;

            case BlockStatementSyntax block:
                ApplyStatementEffects(block, context, tracked);
                break;
        }
    }

    private static void ApplyStatementEffects(
        BlockStatementSyntax? block,
        SyntaxNodeAnalysisContext context,
        Dictionary<LocalSymbol, Location> tracked)
    {
        if (block is null)
            return;

        foreach (var statement in block.Statements)
            ApplyStatementEffects(statement, context, tracked);
    }

    private static void TrackDeclaration(
        VariableDeclarationSyntax declaration,
        bool isUseDeclaration,
        SyntaxNodeAnalysisContext context,
        Dictionary<LocalSymbol, Location> tracked)
    {
        foreach (var declarator in declaration.Declarators)
        {
            if (context.SemanticModel.GetDeclaredSymbol(declarator) is not LocalSymbol local)
                continue;

            tracked.Remove(local);

            if (isUseDeclaration ||
                declarator.Initializer?.Value is not { } initializer ||
                !TryGetDisposableProducer(initializer, context))
            {
                continue;
            }

            tracked[local] = declarator.Identifier.GetLocation();
        }
    }

    private static void TrackAssignment(
        AssignmentStatementSyntax assignment,
        SyntaxNodeAnalysisContext context,
        Dictionary<LocalSymbol, Location> tracked)
    {
        if (!TryGetDisposableProducer(assignment.Right, context))
            return;

        if (assignment.IsDiscard)
        {
            Report(context, assignment.Right.GetLocation());
            return;
        }

        if (TryGetLocalSymbol(assignment.Left, context.SemanticModel) is not { } local)
            return;

        if (tracked.TryGetValue(local, out var previous))
            Report(context, previous);

        tracked[local] = assignment.Left.GetLocation();
    }

    private static void TrackExpressionStatement(
        ExpressionStatementSyntax expressionStatement,
        SyntaxNodeAnalysisContext context,
        Dictionary<LocalSymbol, Location> tracked)
    {
        var model = context.SemanticModel;
        var expression = expressionStatement.Expression;
        if (UnusedExpressionResultAnalyzer.IsImplicitValueReturnTarget(expressionStatement, model))
        {
            // Returning a local transfers ownership just as an explicit return does.
            if (tracked.Count != 0 && TryGetLocalSymbol(expression, model) is { } returned)
                tracked.Remove(returned);
            return;
        }

        if (model.GetOperation(expression) is not { } operation)
            return;

        operation = UnwrapParenthesized(operation);
        if (operation is InvocationOperation invocation && IsDisposeInvocation(invocation))
        {
            if (tracked.Count != 0 && TryGetInvocationReceiverLocal(invocation, model) is { } disposed)
                tracked.Remove(disposed);
            return;
        }

        if (TryGetDisposableProducer(operation, context.Compilation))
            Report(context, expression.GetLocation());
    }

    private static void ApplyReturnStatement(
        ReturnStatementSyntax returnStatement,
        SyntaxNodeAnalysisContext context,
        Dictionary<LocalSymbol, Location> tracked)
    {
        if (tracked.Count != 0 && returnStatement.Expression is { } expression &&
            TryGetLocalSymbol(expression, context.SemanticModel) is { } returnedLocal)
        {
            tracked.Remove(returnedLocal);
        }

        ReportAndClear(context, tracked);
    }

    private static void ReportAndClear(
        SyntaxNodeAnalysisContext context,
        Dictionary<LocalSymbol, Location> tracked)
    {
        if (tracked.Count == 0)
            return;

        foreach (var location in tracked.Values.OrderBy(static location => location.SourceSpan.Start))
            Report(context, location);

        tracked.Clear();
    }

    private static bool TryGetDisposableProducer(
        ExpressionSyntax expression,
        SyntaxNodeAnalysisContext context)
    {
        var operation = context.SemanticModel.GetOperation(expression);
        return operation is not null &&
               TryGetDisposableProducer(operation, context.Compilation);
    }

    private static bool TryGetDisposableProducer(
        Operation operation,
        Compilation compilation)
    {
        operation = UnwrapParenthesized(operation);

        switch (operation)
        {
            case ConversionOperation conversion:
                if (conversion.Operand is not null &&
                    TryGetDisposableProducer(conversion.Operand, compilation) &&
                    SupportsSyncDispose(compilation, conversion.Type ?? conversion.Operand.Type))
                {
                    return true;
                }

                return false;

            case AwaitOperation awaitOperation:
                if (awaitOperation.Operation is not null &&
                    TryGetDisposableProducer(awaitOperation.Operation, compilation) &&
                    SupportsSyncDispose(compilation, awaitOperation.Type))
                {
                    return true;
                }

                return false;

            case InvocationOperation invocation:
                if (IsDisposeInvocation(invocation))
                    return false;

                var resultType = invocation.TargetMethod.IsConstructor
                    ? invocation.Type ?? invocation.TargetMethod.ContainingType
                    : invocation.TargetMethod.ReturnType;

                return SupportsSyncDispose(compilation, resultType);

            case ObjectCreationOperation objectCreation:
                return SupportsSyncDispose(compilation, objectCreation.Type);

            default:
                return false;
        }
    }

    private static LocalSymbol? TryGetInvocationReceiverLocal(
        InvocationOperation invocation,
        SemanticModel semanticModel)
    {
        if (invocation.Syntax is InvocationExpressionSyntax { Expression: MemberAccessExpressionSyntax memberAccess })
            return TryGetLocalSymbol(memberAccess.Expression, semanticModel);

        return TryGetLocalSymbol(invocation.Instance);
    }

    private static bool IsDisposeInvocation(InvocationOperation invocation)
        => invocation.TargetMethod.Name == nameof(IDisposable.Dispose) &&
           invocation.TargetMethod.Parameters.Length == 0 &&
           !invocation.TargetMethod.IsStatic;

    private static Operation UnwrapParenthesized(Operation operation)
    {
        while (operation is ParenthesizedOperation { Operand: { } operand })
            operation = operand;

        return operation;
    }

    private static LocalSymbol? TryGetLocalSymbol(SyntaxNode syntax, SemanticModel semanticModel)
    {
        var operation = semanticModel.GetOperation(syntax);
        if (operation is not null)
            return TryGetLocalSymbol(operation);

        return semanticModel.GetSymbolInfo(syntax).Symbol?.UnderlyingSymbol as LocalSymbol;
    }

    private static LocalSymbol? TryGetLocalSymbol(Operation? operation)
    {
        operation = operation is null ? null : UnwrapParenthesized(operation);

        while (operation is ConversionOperation { Operand: { } operand })
            operation = UnwrapParenthesized(operand);

        return operation switch
        {
            LocalReferenceOperation localReference => localReference.Local,
            VariableReferenceOperation variableReference => variableReference.Variable,
            _ => null
        };
    }

    private static bool SupportsSyncDispose(Compilation compilation, TypeSymbol? type)
        => type is not null &&
           type.TypeKind != TypeKind.Error &&
           UseDisposalUtilities.SupportsUseDisposal(compilation, type, preferAsync: false);

    private static void Report(SyntaxNodeAnalysisContext context, Location location)
        => context.ReportDiagnostic(Diagnostic.Create(Descriptor, location));
}
