using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : CheckedBindingServices
{
    internal static bool IsCheckedContext(SyntaxNode? syntax, bool defaultValue = false) =>
        CheckedBinding.IsCheckedContext(syntax, defaultValue);

    TypeSymbol CheckedBindingServices.ErrorType => Compilation.ErrorTypeSymbol;

    SyntaxNode? CheckedBindingServices.SyntaxFor(BoundExpression expression) => RequiredSemanticModel.GetSyntax(expression);

    TypeSymbol? CheckedBindingServices.Target(CheckedExpressionSyntax syntax) => GetScopedTargetType(syntax);

    BoundExpression CheckedBindingServices.Operand(ExpressionSyntax syntax, TypeSymbol? target) =>
        target is null ? BindExpression(syntax) : BindExpressionWithTargetType(syntax, target);

    internal bool TryEvaluateConstant(BoundExpression expression, SyntaxNode syntax, out object? value) =>
        CheckedBinding.TryEvaluateConstant(this, expression, syntax, out value);
}
