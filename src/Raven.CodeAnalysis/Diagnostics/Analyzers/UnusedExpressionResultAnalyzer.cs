using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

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

        if (expression.Parent is not ExpressionStatementSyntax statement ||
            IsImplicitValueReturnTarget(statement, context.SemanticModel) ||
            context.SemanticModel.GetTypeInfo(unwrap.Expression).Type is not NamedTypeSymbol carrier ||
            !HasHandlingObligation(carrier))
            return;

        var success = carrier.TypeArguments[0];
        if (HasHandlingObligation(success) ||
            (ReturnsValue(success) && IsTrailingValueInUnitCallable(statement, context.SemanticModel)))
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

        if (Unwrap(operation).Kind is OperationKind.TypeExpression or OperationKind.NamespaceExpression or OperationKind.Invalid)
            return;

        if (IsImplicitValueReturnTarget(expressionStatement, context.SemanticModel))
            return;

        if (!ReturnsValue(operation.Type))
            return;

        var isTrailingValueInUnitCallable =
            IsTrailingValueInUnitCallable(expressionStatement, context.SemanticModel);
        var isFullReturnedValueHandling =
            context.Compilation.Options.ReturnedValueHandlingMode == ReturnedValueHandlingMode.Full;

        if (!isTrailingValueInUnitCallable &&
            !HasHandlingObligation(operation.Type) &&
            !IsValueFormingExpression(operation) &&
            !(isFullReturnedValueHandling && IsUnhandledMemberResult(operation)))
        {
            return;
        }

        context.ReportDiagnostic(Diagnostic.Create(Descriptor, operation.Syntax.GetLocation()));
    }

    private static bool HasHandlingObligation(TypeSymbol? type)
        => type is NamedTypeSymbol { ContainingType: null } named &&
            ((named.Name == "Result" && named.Arity == 2) ||
             (named.Name == OptionalFacts.TypeName && named.Arity == 1)) &&
            named.ContainingNamespace?.ToMetadataName() == "System";

    private static bool IsValueFormingExpression(Operation operation)
    {
        operation = Unwrap(operation);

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
        operation = Unwrap(operation);

        return operation switch
        {
            InvocationOperation => true,
            PropertyReferenceOperation => true,
            FieldReferenceOperation => true,
            MemberReferenceOperation => true,
            ConditionalAccessOperation { WhenNotNull: { } whenNotNull } =>
                IsUnhandledMemberResult(whenNotNull),
            AwaitOperation { Operation: { } awaitedOperation } =>
                IsUnhandledMemberResult(awaitedOperation),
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

    internal static bool IsImplicitValueReturnTarget(
        ExpressionStatementSyntax expressionStatement,
        SemanticModel semanticModel,
        bool useAsyncResultType = false)
    {
        SyntaxNode? blockNode = expressionStatement.Parent;
        SyntaxList<StatementSyntax> statements;

        switch (blockNode)
        {
            case BlockStatementSyntax blockStatement:
                statements = blockStatement.Statements;
                break;
            case BlockSyntax blockExpression:
                statements = blockExpression.Statements;
                break;
            default:
                return false;
        }

        if (statements.Count == 0)
            return false;

        var trailingStatement = statements[^1];
        if (trailingStatement.SyntaxTree != expressionStatement.SyntaxTree ||
            trailingStatement.Span != expressionStatement.Span)
        {
            return false;
        }

        if (blockNode is BlockSyntax branchBlock &&
            IsBranchValueConsumed(branchBlock, semanticModel, useAsyncResultType))
        {
            return true;
        }

        return CallableReturnsValue(GetCallableOwner(blockNode), semanticModel, useAsyncResultType);
    }

    private static bool CallableReturnsValue(SyntaxNode? owner, SemanticModel semanticModel, bool useAsyncResultType)
    {
        if (useAsyncResultType && owner is not null &&
            semanticModel.GetDeclaredSymbol(owner) is MethodSymbol { IsAsync: true } asyncMethod)
        {
            return ReturnsValue(AsyncReturnTypeUtilities.ExtractAsyncResultType(
                semanticModel.Compilation, asyncMethod.ReturnType));
        }

        return owner switch
        {
            PropertyDeclarationSyntax property => ReturnsValue((semanticModel.GetDeclaredSymbol(property) as PropertySymbol)?.Type),
            IndexerDeclarationSyntax indexer => ReturnsValue((semanticModel.GetDeclaredSymbol(indexer) as PropertySymbol)?.Type),
            BaseMethodDeclarationSyntax method => ReturnsValue(semanticModel.GetDeclaredSymbol(method) as MethodSymbol),
            FunctionStatementSyntax function => ReturnsValue(semanticModel.GetDeclaredSymbol(function) as MethodSymbol),
            AccessorDeclarationSyntax accessor => AccessorReturnsValue(accessor, semanticModel),
            FunctionExpressionSyntax functionExpression => LambdaReturnsValue(functionExpression, semanticModel),
            _ => false,
        };
    }

    private static bool IsTrailingValueInUnitCallable(
        ExpressionStatementSyntax expressionStatement,
        SemanticModel semanticModel)
    {
        if (!TryGetTrailingBlock(expressionStatement, out var blockNode))
            return false;

        TypeSymbol? returnType = GetCallableOwner(blockNode) switch
        {
            BaseMethodDeclarationSyntax method =>
                (semanticModel.GetDeclaredSymbol(method) as MethodSymbol)?.ReturnType,
            FunctionStatementSyntax function =>
                (semanticModel.GetDeclaredSymbol(function) as MethodSymbol)?.ReturnType,
            AccessorDeclarationSyntax accessor =>
                GetAccessorReturnType(accessor, semanticModel),
            FunctionExpressionSyntax functionExpression =>
                GetLambdaReturnType(functionExpression, semanticModel),
            _ => null,
        };

        return returnType?.SpecialType is SpecialType.System_Unit or SpecialType.System_Void;
    }

    private static SyntaxNode? GetCallableOwner(SyntaxNode blockNode)
        => blockNode.Parent is ArrowExpressionClauseSyntax arrowExpression
            ? arrowExpression.Parent
            : blockNode.Parent;

    private static bool TryGetTrailingBlock(
        ExpressionStatementSyntax expressionStatement,
        [NotNullWhen(true)] out SyntaxNode? blockNode)
    {
        blockNode = expressionStatement.Parent;
        var statements = blockNode switch
        {
            BlockStatementSyntax blockStatement => blockStatement.Statements,
            BlockSyntax blockExpression => blockExpression.Statements,
            _ => default,
        };

        if (statements.Count == 0)
            return false;

        var trailingStatement = statements[^1];
        return trailingStatement.SyntaxTree == expressionStatement.SyntaxTree &&
               trailingStatement.Span == expressionStatement.Span;
    }

    private static bool IsBranchValueConsumed(BlockSyntax blockExpression, SemanticModel semanticModel, bool useAsyncResultType)
    {
        SyntaxNode current = blockExpression;

        while (true)
        {
            switch (current.Parent)
            {
                case IfExpressionSyntax ifExpression
                    when ifExpression.Expression.SyntaxTree == current.SyntaxTree &&
                         ifExpression.Expression.Span == current.Span:
                    current = ifExpression;
                    continue;

                case IfPatternExpressionSyntax ifPatternExpression
                    when ifPatternExpression.Expression.SyntaxTree == current.SyntaxTree &&
                         ifPatternExpression.Expression.Span == current.Span:
                    current = ifPatternExpression;
                    continue;

                case ElseExpressionClauseSyntax { Parent: IfExpressionSyntax ifExpression } elseClause
                    when elseClause.Expression.SyntaxTree == current.SyntaxTree &&
                         elseClause.Expression.Span == current.Span:
                    current = ifExpression;
                    continue;

                case ElseExpressionClauseSyntax { Parent: IfPatternExpressionSyntax ifPatternExpression } elseClause
                    when elseClause.Expression.SyntaxTree == current.SyntaxTree &&
                         elseClause.Expression.Span == current.Span:
                    current = ifPatternExpression;
                    continue;

                case MatchArmSyntax { Parent: MatchExpressionSyntax matchExpression } matchArm
                    when matchArm.Expression.SyntaxTree == current.SyntaxTree &&
                         matchArm.Expression.Span == current.Span:
                    current = matchExpression;
                    continue;

                case MatchArmSyntax { Parent: PostfixMatchExpressionSyntax matchExpression } matchArm
                    when matchArm.Expression.SyntaxTree == current.SyntaxTree &&
                         matchArm.Expression.Span == current.Span:
                    current = matchExpression;
                    continue;

                case ParenthesizedExpressionSyntax parenthesized
                    when parenthesized.Expression.SyntaxTree == current.SyntaxTree &&
                         parenthesized.Expression.Span == current.Span:
                    current = parenthesized;
                    continue;

                case ExpressionStatementSyntax statement:
                    return IsImplicitValueReturnTarget(statement, semanticModel, useAsyncResultType);

                case ArrowExpressionClauseSyntax arrow:
                    return CallableReturnsValue(arrow.Parent, semanticModel, useAsyncResultType);

                case FunctionExpressionSyntax lambda:
                    return CallableReturnsValue(lambda, semanticModel, useAsyncResultType);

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

    private static bool AccessorReturnsValue(AccessorDeclarationSyntax accessor, SemanticModel semanticModel)
    {
        if (accessor.Keyword.Text != "get")
            return false;

        return accessor.Parent?.Parent is PropertyDeclarationSyntax property &&
               semanticModel.GetDeclaredSymbol(property) is PropertySymbol propertySymbol &&
               ReturnsValue(propertySymbol.Type);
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

    private static bool LambdaReturnsValue(FunctionExpressionSyntax functionExpression, SemanticModel semanticModel)
        => ReturnsValue(GetLambdaReturnType(functionExpression, semanticModel));

    private static TypeSymbol? GetLambdaReturnType(
        FunctionExpressionSyntax functionExpression,
        SemanticModel semanticModel)
    {
        var typeInfo = semanticModel.GetTypeInfo(functionExpression);
        var delegateType = typeInfo.ConvertedType as NamedTypeSymbol ?? typeInfo.Type as NamedTypeSymbol;
        return delegateType?.GetDelegateInvokeMethod()?.ReturnType;
    }

    private static bool ReturnsValue(MethodSymbol? method)
        => ReturnsValue(method?.ReturnType);

    private static bool ReturnsValue(TypeSymbol? type)
        => type is not null &&
           type.SpecialType is not SpecialType.System_Unit and not SpecialType.System_Void &&
           type.TypeKind is not TypeKind.Error;
}
