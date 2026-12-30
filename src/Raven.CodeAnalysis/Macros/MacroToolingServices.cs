using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal interface MacroToolingServices
{
    bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous);
    TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken);
    FreestandingMacroExpansionResult? GetFreestandingMacroExpansion(SyntaxNode syntax, CancellationToken cancellationToken);
}
