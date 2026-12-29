using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class SingleStatementBlockBodyCodeFixProvider : CodeFixProvider
{
    private const string EquivalenceKey = nameof(SingleStatementBlockBodyCodeFixProvider);
    private static readonly ImmutableArray<string> FixableIds = [SingleStatementBlockBodyAnalyzer.DiagnosticId];

    public override IEnumerable<string> FixableDiagnosticIds => FixableIds;

    public override FixAllProvider GetFixAllProvider() => WellKnownFixAllProviders.BatchFixer;

    public override void RegisterCodeFixes(CodeFixContext context)
    {
        var diagnostic = context.Diagnostic;
        if (!string.Equals(diagnostic.Id, SingleStatementBlockBodyAnalyzer.DiagnosticId, StringComparison.OrdinalIgnoreCase))
            return;

        if (!diagnostic.Location.IsInSource)
            return;

        var syntaxTree = context.Document.SyntaxTree;
        var root = syntaxTree?.GetRoot(context.CancellationToken);
        if (root is null)
            return;

        var anchorNode = root.FindNode(diagnostic.Location.SourceSpan, getInnermostNodeForTie: true);
        var block = TryGetBodyBlock(anchorNode) ?? anchorNode.FirstAncestorOrSelf<BlockStatementSyntax>();
        if (block is null)
            return;

        if (BodyStyleAnalysis.GetConvertibleExpression(block) is not { } expression)
            return;

        var change = new TextChange(block.Span, $"=> {expression}");
        context.RegisterCodeFix(
            CodeAction.CreateTextChange(
                "Convert to expression body",
                context.Document.Id,
                change,
                EquivalenceKey));
    }

    internal static BlockStatementSyntax? TryGetBodyBlock(SyntaxNode node)
    {
        for (SyntaxNode? current = node; current is not null; current = current.Parent)
        {
            switch (current)
            {
                case MethodDeclarationSyntax method: return method.Body;
                case FunctionStatementSyntax function: return function.Body;
                case AccessorDeclarationSyntax accessor: return accessor.Body;
                case ConstructorDeclarationSyntax constructor: return constructor.Body;
                case OperatorDeclarationSyntax op: return op.Body;
                case ConversionOperatorDeclarationSyntax conversion: return conversion.Body;
            }
        }

        return null;
    }
}
