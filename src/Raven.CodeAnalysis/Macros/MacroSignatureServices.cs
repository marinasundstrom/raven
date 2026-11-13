using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal interface MacroSignatureServices
{
    SyntaxTree SyntaxTree { get; }
    bool TryGetLocalParameterBindings(SyntaxNode invocation, string name, TypeSyntax nameSyntax, MacroKind expectedKind,
        out ImmutableArray<MacroParameterBinding> bindings);
    bool TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous);
    bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous);
}
