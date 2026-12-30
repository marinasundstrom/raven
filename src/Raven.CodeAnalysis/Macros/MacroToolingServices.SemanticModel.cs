using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

internal sealed partial class SemanticModelMacroToolingServices(SemanticModel semanticModel) : MacroTokenInfoServices
{
    public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        => ((MacroResolutionServices)semanticModel.Compilation).TryResolveFreestandingMacro(context, name, out macro, out isAmbiguous);

    public TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken)
        => new(semanticModel.Compilation, semanticModel, invocation, macro, cancellationToken);

    public FreestandingMacroExpansionResult? GetFreestandingMacroExpansion(SyntaxNode syntax, CancellationToken cancellationToken)
        => semanticModel.GetFreestandingMacroExpansion(syntax, cancellationToken);

    public ImmutableArray<MacroFragmentRegion> GetFragmentRegions(SyntaxNode syntax, CancellationToken cancellationToken)
        => semanticModel.GetMacroFragmentRegionsCore(syntax, cancellationToken);

    public Symbol CreateFragmentLocalSymbol(SyntaxNode syntax, MacroFragmentLocal local, TextSpan span)
    {
        var binder = semanticModel.GetBinder(syntax);
        var containingSymbol = binder.ContainingSymbol ?? semanticModel.Compilation.GlobalNamespace;
        return new SourceLocalSymbol(
            local.Name,
            local.Type,
            isMutable: false,
            containingSymbol,
            containingSymbol.ContainingType,
            containingSymbol as NamespaceSymbol ?? containingSymbol.ContainingNamespace,
            [Location.Create(semanticModel.SyntaxTree, span)],
            declaringSyntaxReferences: []);
    }
}
