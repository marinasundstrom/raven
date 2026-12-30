using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

// Defaults are signature expressions, but declaration binders cannot bind their
// values. Diagnostic traversal and semantic queries must use an expression binder
// rather than cache an error that a later signature-completion pass will reuse.
internal sealed class ParameterDefaultValueBinder(Binder parent)
    : BlockBinder(parent.ContainingSymbol ?? parent.Compilation.Assembly, parent)
{
    public override BoundExpression BindExpression(ExpressionSyntax expression)
    {
        if (expression.Parent is EqualsValueClauseSyntax { Parent: ParameterSyntax parameter } &&
            ParameterSyntaxUtilities.GetDeclaredTypeSyntax(parameter) is { } typeSyntax)
        {
            if (typeSyntax is ByRefTypeSyntax byRefType)
                typeSyntax = byRefType.ElementType;

            using var targetType = PushTargetType(BindTypeSyntax(typeSyntax).ResolvedType, expression);
            return base.BindExpression(expression);
        }

        return base.BindExpression(expression);
    }
}
