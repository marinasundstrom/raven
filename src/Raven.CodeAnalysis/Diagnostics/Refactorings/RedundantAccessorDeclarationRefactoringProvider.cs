using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class RedundantAccessorDeclarationRefactoringProvider : CodeRefactoringProvider
{
    public override void RegisterRefactorings(CodeRefactoringContext context)
    {
        if (!RefactoringSelectionHelper.TryGetSelectedNode(context, out _, out _, out var node))
            return;

        var accessorList = node.FirstAncestorOrSelf<AccessorListSyntax>();
        if (accessorList is null || !RefactoringSelectionHelper.IntersectsSelection(context, accessorList.Span))
            return;

        var isRedundant = accessorList.Parent switch
        {
            PropertyDeclarationSyntax property => RedundantAccessorDeclarationAnalyzer.IsRedundant(
                property.BindingKeyword.Kind,
                accessorList),
            IndexerDeclarationSyntax indexer => RedundantAccessorDeclarationAnalyzer.IsRedundant(
                indexer.BindingKeyword.Kind,
                accessorList),
            _ => false
        };

        if (!isRedundant)
            return;

        context.RegisterRefactoring(
            CodeAction.CreateTextChange(
                "Remove redundant accessor list",
                context.Document.Id,
                RedundantAccessorDeclarationCodeFixProvider.CreateChange(context.Document.Text, accessorList.Span)));
    }
}
