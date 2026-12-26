using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation : MacroResolutionServices
{
    bool MacroResolutionServices.TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous)
        => GetMacroRegistry().TryResolveAttachedMacro(SyntaxTrees, context, name, out macro, out isAmbiguous);

    bool MacroResolutionServices.TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        => GetMacroRegistry().TryResolveFreestandingMacro(SyntaxTrees, context, name, out macro, out isAmbiguous);

    bool MacroResolutionServices.TryResolveLocalMacro(SyntaxNode context, string name, int arity, out MacroKind kind, out bool isAmbiguous)
    {
        if (TryResolveLocalMacroDeclarationSymbol(context, name, arity, out var symbol, out isAmbiguous))
        {
            kind = symbol.MacroKind;
            return true;
        }

        kind = default;
        return false;
    }
}
