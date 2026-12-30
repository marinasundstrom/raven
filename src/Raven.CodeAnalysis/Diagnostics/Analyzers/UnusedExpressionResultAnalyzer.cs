using System.Collections.Immutable;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class UnusedExpressionResultAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9034";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Expression result is not used",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "Expression result is not used; assign it to '_' to discard it explicitly.",
        category: "Usage",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override ImmutableArray<DiagnosticDescriptor> SupportedDiagnostics => [Descriptor];

    public override void Initialize(AnalysisContext context)
    {
        context.RegisterOperationAction(AnalyzeExpressionStatement, OperationKind.ExpressionStatement);
        context.RegisterSyntaxNodeAction(AnalyzeUnwrapStatement, SyntaxKind.SuppressNullableWarningExpression);
    }

    private static void AnalyzeUnwrapStatement(SyntaxNodeAnalysisContext context)
    {
        var unwrap = (PostfixOperatorExpressionSyntax)context.Node;
        SyntaxNode expression = unwrap;
        while (expression.Parent is ParenthesizedExpressionSyntax parent)
            expression = parent;

        if (expression.Parent is not ExpressionStatementSyntax statement)
            return;

        var tail = ClassifyTail(statement, context.SemanticModel, false);
        if (tail == Tail.Returned ||
            context.SemanticModel.GetTypeInfo(unwrap.Expression).Type is not NamedTypeSymbol carrier ||
            !HasHandlingObligation(carrier))
            return;

        var success = carrier.TypeArguments[0];
        if (HasHandlingObligation(success) ||
            (ReturnsValue(success) && tail == Tail.Unit))
            context.ReportDiagnostic(Diagnostic.Create(Descriptor, expression.GetLocation()));
    }

    private static void AnalyzeExpressionStatement(OperationAnalysisContext context)
    {
        if (context.Operation is not ExpressionStatementOperation
            {
                Syntax: ExpressionStatementSyntax expressionStatement,
                Operation: { } operation
            })
        {
            return;
        }

        var value = Unwrap(operation);
        if (value.Kind is OperationKind.TypeExpression or OperationKind.NamespaceExpression or OperationKind.Invalid)
            return;

        var type = operation.Type;
        if (!ReturnsValue(type))
            return;

        var tail = ClassifyTail(expressionStatement, context.SemanticModel, false);
        if (tail == Tail.Returned)
            return;

        if (tail != Tail.Unit && !HasHandlingObligation(type) && !IsValueFormingExpression(value) &&
            !(context.Compilation.Options.ReturnedValueHandlingMode == ReturnedValueHandlingMode.Full &&
              IsUnhandledMemberResult(value)))
            return;

        context.ReportDiagnostic(Diagnostic.Create(Descriptor, operation.Syntax.GetLocation()));
    }

    private static bool HasHandlingObligation(TypeSymbol? type)
        => type is NamedTypeSymbol { ContainingType: null } named &&
            ((named.Name == "Result" && named.Arity == 2) ||
             (named.Name == OptionalFacts.TypeName && named.Arity == 1)) &&
            named.ContainingNamespace?.ToMetadataName() == "System";

    private static bool IsValueFormingExpression(Operation operation)
    {
        // Propagation has already tested the carrier and may exit the function.
        // The extracted type and the surrounding tail determine any remaining obligation.
        if (operation.Syntax is PropagateExpressionSyntax)
            return false;

        return operation switch
        {
            LiteralOperation => true,
            LocalReferenceOperation => true,
            VariableReferenceOperation => true,
            ParameterReferenceOperation => true,
            UnaryOperation => true,
            BinaryOperation => true,
            TupleOperation => true,
            _ => false,
        };
    }

    private static bool IsUnhandledMemberResult(Operation operation)
    {
        return operation switch
        {
            InvocationOperation => true,
            PropertyReferenceOperation => true,
            FieldReferenceOperation => true,
            MemberReferenceOperation => true,
            ConditionalAccessOperation { WhenNotNull: { } whenNotNull } =>
                IsUnhandledMemberResult(Unwrap(whenNotNull)),
            AwaitOperation { Operation: { } awaitedOperation } =>
                IsUnhandledMemberResult(Unwrap(awaitedOperation)),
            _ => false,
        };
    }

    private static Operation Unwrap(Operation operation)
    {
        while (true)
        {
            switch (operation)
            {
                case ParenthesizedOperation { Operand: { } operand }:
                    operation = operand;
                    continue;

                case ConversionOperation { Operand: { } operand }:
                    operation = operand;
                    continue;

                default:
                    return operation;
            }
        }
    }

    private enum Tail { None, Returned, Unit }

    internal static bool IsImplicitValueReturnTarget(
        ExpressionStatementSyntax expressionStatement,
        SemanticModel semanticModel,
        bool useAsyncResultType = false)
        => ClassifyTail(expressionStatement, semanticModel, useAsyncResultType) == Tail.Returned;

    private static Tail ClassifyTail(ExpressionStatementSyntax statement, SemanticModel model, bool useAsyncResultType)
    {
        var block = statement.Parent;
        var statements = block switch
        {
            BlockStatementSyntax body => body.Statements,
            BlockSyntax expression => expression.Statements,
            _ => default,
        };
        if (statements.Count == 0 || !SameLocation(statements[^1], statement))
            return Tail.None;

        if (block is BlockSyntax branch && IsBranchValueConsumed(branch, model, useAsyncResultType))
            return Tail.Returned;

        var owner = block?.Parent is ArrowExpressionClauseSyntax arrow ? arrow.Parent : block?.Parent;
        return ClassifyCallable(owner, model, useAsyncResultType);
    }

    private static Tail ClassifyCallable(SyntaxNode? owner, SemanticModel model, bool useAsyncResultType)
    {
        if (owner is null)
            return Tail.None;

        var declared = useAsyncResultType || owner is BaseMethodDeclarationSyntax or FunctionStatementSyntax
            or PropertyDeclarationSyntax or IndexerDeclarationSyntax
            ? model.GetDeclaredSymbol(owner) : null;

        // Async lambdas also have a method symbol. Their delegate returns the task itself.
        if (useAsyncResultType && declared is MethodSymbol { IsAsync: true } asyncMethod)
            return ClassifyType(AsyncReturnTypeUtilities.ExtractAsyncResultType(model.Compilation, asyncMethod.ReturnType));

        return owner switch
        {
            PropertyDeclarationSyntax or IndexerDeclarationSyntax =>
                ReturnsValue((declared as PropertySymbol)?.Type) ? Tail.Returned : Tail.None,
            BaseMethodDeclarationSyntax or FunctionStatementSyntax => ClassifyType((declared as MethodSymbol)?.ReturnType),
            AccessorDeclarationSyntax accessor => ClassifyType(GetAccessorReturnType(accessor, model)),
            FunctionExpressionSyntax lambda => ClassifyType(GetLambdaReturnType(lambda, model)),
            _ => Tail.None,
        };
    }

    private static Tail ClassifyType(TypeSymbol? type)
    {
        if (ReturnsValue(type))
            return Tail.Returned;

        return type?.SpecialType is SpecialType.System_Unit or SpecialType.System_Void ? Tail.Unit : Tail.None;
    }

    private static bool SameLocation(SyntaxNode left, SyntaxNode right)
        => left.SyntaxTree == right.SyntaxTree && left.Span == right.Span;

    private static bool IsBranchValueConsumed(BlockSyntax blockExpression, SemanticModel semanticModel, bool useAsyncResultType)
    {
        SyntaxNode current = blockExpression;

        while (true)
        {
            switch (current.Parent)
            {
                case IfExpressionSyntax ifExpression
                    when SameLocation(ifExpression.Expression, current):
                    current = ifExpression;
                    continue;

                case IfPatternExpressionSyntax ifPatternExpression
                    when SameLocation(ifPatternExpression.Expression, current):
                    current = ifPatternExpression;
                    continue;

                case ElseExpressionClauseSyntax { Parent: IfExpressionSyntax ifExpression } elseClause
                    when SameLocation(elseClause.Expression, current):
                    current = ifExpression;
                    continue;

                case ElseExpressionClauseSyntax { Parent: IfPatternExpressionSyntax ifPatternExpression } elseClause
                    when SameLocation(elseClause.Expression, current):
                    current = ifPatternExpression;
                    continue;

                case MatchArmSyntax { Parent: MatchExpressionSyntax matchExpression } matchArm
                    when SameLocation(matchArm.Expression, current):
                    current = matchExpression;
                    continue;

                case MatchArmSyntax { Parent: PostfixMatchExpressionSyntax matchExpression } matchArm
                    when SameLocation(matchArm.Expression, current):
                    current = matchExpression;
                    continue;

                case ParenthesizedExpressionSyntax parenthesized
                    when SameLocation(parenthesized.Expression, current):
                    current = parenthesized;
                    continue;

                case ExpressionStatementSyntax statement:
                    return IsImplicitValueReturnTarget(statement, semanticModel, useAsyncResultType);

                case ArrowExpressionClauseSyntax arrow:
                    return ClassifyCallable(arrow.Parent, semanticModel, useAsyncResultType) == Tail.Returned;

                case FunctionExpressionSyntax lambda:
                    return ClassifyCallable(lambda, semanticModel, useAsyncResultType) == Tail.Returned;

                default:
                    return current.Parent is not null
                        and not FunctionExpressionSyntax
                        and not BaseMethodDeclarationSyntax
                        and not FunctionStatementSyntax
                        and not AccessorDeclarationSyntax
                        and not ArrowExpressionClauseSyntax;
            }
        }
    }

    private static TypeSymbol? GetAccessorReturnType(
        AccessorDeclarationSyntax accessor,
        SemanticModel semanticModel)
    {
        if (accessor.Keyword.Text != "get")
            return semanticModel.Compilation.GetSpecialType(SpecialType.System_Unit);

        return accessor.Parent?.Parent is PropertyDeclarationSyntax property &&
               semanticModel.GetDeclaredSymbol(property) is PropertySymbol propertySymbol
            ? propertySymbol.Type
            : null;
    }

    private static TypeSymbol? GetLambdaReturnType(
        FunctionExpressionSyntax functionExpression,
        SemanticModel semanticModel)
    {
        var typeInfo = semanticModel.GetTypeInfo(functionExpression);
        var delegateType = typeInfo.ConvertedType as NamedTypeSymbol ?? typeInfo.Type as NamedTypeSymbol;
        return delegateType?.GetDelegateInvokeMethod()?.ReturnType;
    }

    private static bool ReturnsValue(TypeSymbol? type)
        => type is not null &&
           type.SpecialType is not SpecialType.System_Unit and not SpecialType.System_Void &&
           type.TypeKind is not TypeKind.Error;
}
