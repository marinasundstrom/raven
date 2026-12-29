using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class StringConcatenationRefactoringProvider : CodeRefactoringProvider
{
    public override void RegisterRefactorings(CodeRefactoringContext context)
    {
        if (!RefactoringSelectionHelper.TryGetSelectedNode(context, out _, out _, out var node) ||
            node.FirstAncestorOrSelf<InfixOperatorExpressionSyntax>() is not { } concat ||
            !RefactoringSelectionHelper.IntersectsSelection(context, concat.Span))
            return;

        if (StringConcatenationEdit.Create(context.Document, concat, context.CancellationToken, null, null) is { } action)
            context.RegisterRefactoring(action);
    }
}
