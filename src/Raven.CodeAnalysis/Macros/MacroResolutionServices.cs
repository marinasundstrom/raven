using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal interface MacroResolutionServices
{
    bool TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous);

    bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous);

    bool TryResolveLocalMacro(SyntaxNode context, string name, int arity, out MacroKind kind, out bool isAmbiguous);
}
