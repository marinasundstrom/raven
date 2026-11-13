using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal sealed partial class SemanticModelMacroToolingServices : MacroSignatureServices
{
    public bool TryGetLocalParameterBindings(SyntaxNode invocation, string name, TypeSyntax nameSyntax, MacroKind expectedKind,
        out ImmutableArray<MacroParameterBinding> bindings)
    {
        if (semanticModel.Compilation.TryResolveLocalMacroDeclarationSymbol(invocation, name, nameSyntax.GetMacroArity(),
                out var definition, out _) && definition.MacroKind == expectedKind)
        {
            bindings = semanticModel.ConstructLocalMacroSymbol(nameSyntax, definition).ParameterBindings;
            return true;
        }
        bindings = ImmutableArray<MacroParameterBinding>.Empty;
        return false;
    }

    public bool TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous)
        => ((MacroResolutionServices)semanticModel.Compilation).TryResolveAttachedMacro(context, name, out macro, out isAmbiguous);
}
