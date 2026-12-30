using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected ComprehensionBody BindComprehensionBody(ComprehensionServices services,
        CollectionElementSyntax syntax, SyntaxToken keyword, ExpressionOrPatternSyntax target, TypeSymbol iterationType,
        ExpressionSyntax? filter, ExpressionSyntax selector, TypeSymbol? selectorType,
        ExpressionSyntax? value = null, TypeSymbol? valueType = null)
    {
        var scope = EnterBlockScope();
        try
        {
            return ComprehensionBinding.Bind(services, _diagnostics, syntax, keyword, target, iterationType,
                filter, selector, selectorType, value, valueType);
        }
        finally
        {
            ExitBlockScope(scope);
        }
    }
}
