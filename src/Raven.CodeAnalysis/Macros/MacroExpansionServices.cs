using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal interface MacroExpansionServices : MacroResolutionServices
{
    void RecordAttachedExpansionInvocation();
    void RecordFreestandingExpansionInvocation();
    AttachedMacroContext CreateAttachedContext(DeclarationAttachmentSyntax attribute, SyntaxNode target, SyntaxNode current, CancellationToken cancellationToken);
    TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken);
    FreestandingMacroContext CreateFreestandingContext(FreestandingMacroInvocation invocation, CancellationToken cancellationToken);
    ImmutableArray<TypeSymbol> ResolveMacroTypeArguments(TypeSyntax name);
    void RegisterGeneratedSyntaxTree(SyntaxTree tree);
}
