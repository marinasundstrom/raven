using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private TypeInfo? GetAvailableInfixExpressionType(InfixOperatorExpressionSyntax expression)
    {
        if (expression.OperatorToken.Kind == SyntaxKind.PipeToken)
            return null;

        if (!TryGetAvailableTypeInfo(expression.Left, out var leftInfo) ||
            !TryGetAvailableTypeInfo(expression.Right, out var rightInfo))
        {
            return null;
        }

        var leftType = leftInfo.ConvertedType ?? leftInfo.Type;
        var rightType = rightInfo.ConvertedType ?? rightInfo.Type;
        if (leftType is null ||
            rightType is null ||
            leftType.TypeKind == TypeKind.Error ||
            rightType.TypeKind == TypeKind.Error)
        {
            return null;
        }

        if (!BoundBinaryOperator.TryLookup(Compilation, expression.OperatorToken.Kind, leftType, rightType, out var op) ||
            op.ResultType.TypeKind == TypeKind.Error)
        {
            return null;
        }

        return AvailableTargetConversion(expression, op.ResultType);
    }

    private bool TryGetAvailableAwaitExpressionType(
        PrefixOperatorExpressionSyntax awaitExpression,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;

        if (!TryGetAvailableTypeInfo(awaitExpression.Expression, out var operandTypeInfo))
            return false;

        var operandType = operandTypeInfo.Type ?? operandTypeInfo.ConvertedType;
        if (operandType is null || operandType.TypeKind == TypeKind.Error)
            return false;

        type = AsyncReturnTypeUtilities.ExtractAsyncResultType(Compilation, operandType);
        if (type is not null && type.TypeKind != TypeKind.Error)
            return true;

        if (AwaitablePattern.TryFind(operandType, isAccessible: null, out var awaitable, out _, out _))
        {
            type = awaitable.GetResultMethod.ReturnType;
            if (type.SpecialType == SpecialType.System_Void)
                type = Compilation.GetSpecialType(SpecialType.System_Unit);

            return type is not null && type.TypeKind != TypeKind.Error;
        }

        type = null;
        return false;
    }

    private bool TryGetAvailableTryExpressionType(
        TryExpressionSyntax tryExpression,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;

        if (!TryGetAvailableTypeInfo(tryExpression.Expression, out var expressionTypeInfo))
            return false;

        var expressionType = expressionTypeInfo.Type ?? expressionTypeInfo.ConvertedType;
        if (expressionType is null || expressionType.TypeKind == TypeKind.Error)
            return false;

        var exceptionType = Compilation.GetTypeByMetadataName("System.Exception") ?? Compilation.ErrorTypeSymbol;
        if (exceptionType.TypeKind == TypeKind.Error)
            return false;

        var resultDefinition = Compilation.GetTypeByMetadataName("System.Result`2") as NamedTypeSymbol;
        if (resultDefinition is null &&
            (!TryLookupAvailableNamedType("Result", 2, out resultDefinition) || resultDefinition is null))
        {
            return false;
        }

        type = resultDefinition.Construct(expressionType, exceptionType);
        return true;
    }

    private bool TryGetAvailableLiteralType(ExpressionSyntax expression, out TypeSymbol? type)
    {
        type = null;

        if (expression is InterpolatedStringExpressionSyntax)
        {
            type = Compilation.GetSpecialType(SpecialType.System_String);
            return true;
        }

        if (expression is not LiteralExpressionSyntax literal)
            return false;

        if (literal.Kind == SyntaxKind.NullLiteralExpression)
        {
            type = Compilation.NullTypeSymbol;
            return true;
        }

        type = literal.Token.Value switch
        {
            byte => Compilation.GetSpecialType(SpecialType.System_Byte),
            int => Compilation.GetSpecialType(SpecialType.System_Int32),
            long => Compilation.GetSpecialType(SpecialType.System_Int64),
            float => Compilation.GetSpecialType(SpecialType.System_Single),
            double => Compilation.GetSpecialType(SpecialType.System_Double),
            decimal => Compilation.GetSpecialType(SpecialType.System_Decimal),
            bool => Compilation.GetSpecialType(SpecialType.System_Boolean),
            char => Compilation.GetSpecialType(SpecialType.System_Char),
            string => Compilation.GetSpecialType(SpecialType.System_String),
            _ => null
        };

        return type is not null;
    }
}
