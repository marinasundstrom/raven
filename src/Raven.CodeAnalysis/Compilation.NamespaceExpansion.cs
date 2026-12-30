using System.Threading;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface NamespaceExpansionSource
{
    NamespaceMacroModel GetNamespaceMacroModel(SyntaxTree tree);
}

internal interface NamespaceMacroModel
{
    FreestandingMacroExpansionResult? GetMacroExpansion(FreestandingMacroMemberDeclarationSyntax member, CancellationToken cancellationToken);
    FreestandingMacroExpansionResult? GetMacroExpansion(FreestandingMacroDeclarationSyntax declaration, CancellationToken cancellationToken);
    FreestandingMacroExpansionResult? GetMacroExpansion(FreestandingMacroExpressionSyntax expression, CancellationToken cancellationToken);
}

internal static class NamespaceExpansion
{
    internal static IEnumerable<SyntaxNode> Enumerate(
        NamespaceExpansionSource source, SyntaxNode containerNode, CancellationToken cancellationToken)
    {
        ArgumentNullException.ThrowIfNull(containerNode);
        cancellationToken.ThrowIfCancellationRequested();

        var model = source.GetNamespaceMacroModel(containerNode.SyntaxTree!);
        foreach (var member in containerNode.ChildNodes())
        {
            cancellationToken.ThrowIfCancellationRequested();
            var expansion = member switch
            {
                FreestandingMacroMemberDeclarationSyntax direct => model.GetMacroExpansion(direct, cancellationToken),
                FreestandingMacroDeclarationSyntax declaration => model.GetMacroExpansion(declaration, cancellationToken),
                GlobalStatementSyntax { Statement: ExpressionStatementSyntax { Expression: FreestandingMacroExpressionSyntax invocation } }
                    => model.GetMacroExpansion(invocation, cancellationToken),
                _ => null
            };

            if (expansion is { HasMemberExpansion: true })
            {
                foreach (var generated in expansion.Members)
                {
                    cancellationToken.ThrowIfCancellationRequested();
                    yield return generated;
                }
            }
            else
            {
                yield return expansion?.Node is MemberDeclarationSyntax replacement ? replacement : member;
            }
        }
    }
}
