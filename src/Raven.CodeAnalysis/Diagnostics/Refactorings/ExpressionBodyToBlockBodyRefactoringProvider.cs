namespace Raven.CodeAnalysis.Diagnostics;

public sealed class ExpressionBodyToBlockBodyRefactoringProvider : CodeRefactoringProvider
{
    public override void RegisterRefactorings(CodeRefactoringContext context)
    {
        if (!RefactoringSelectionHelper.TryGetSelectedNode(context, out _, out _, out var node) ||
            ExpressionBodyToBlockBodyCodeFixProvider.FindDeclaration(node) is not { } declaration ||
            !RefactoringSelectionHelper.IntersectsSelection(context, declaration.Span))
            return;

        if (ExpressionBodyToBlockBodyCodeFixProvider.CreateAction(context.Document, declaration, context.CancellationToken, null) is { } action)
            context.RegisterRefactoring(action);
    }
}
