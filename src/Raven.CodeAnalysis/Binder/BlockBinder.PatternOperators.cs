using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : PatternOperatorServices
{
    TypeSymbol PatternOperatorServices.ObjectType => Compilation.GetSpecialType(SpecialType.System_Object);

    TypeSymbol PatternOperatorServices.ErrorType => Compilation.ErrorTypeSymbol;

    BoundPattern PatternOperatorServices.BindArgument(PatternSyntax syntax, TypeSymbol? expected)
        => BindPattern(syntax, expected);

    BoundExpression PatternOperatorServices.BindCondition(ExpressionSyntax syntax)
        => BindBooleanComprehensionCondition(syntax);

    BoundExpression PatternOperatorServices.BindOperand(ExpressionSyntax syntax)
        => BindExpression(syntax);
}
