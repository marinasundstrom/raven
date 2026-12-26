using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroExpansionService
{
    public static ImmutableDictionary<DeclarationAttachmentSyntax, MacroExpansionResult?> ExpandAttachedMacros(
        Compilation compilation, SemanticModel semanticModel, SyntaxNode targetDeclaration,
        DiagnosticBag diagnostics, CancellationToken cancellationToken = default)
        => ExpandAttachedMacros(new SemanticModelMacroExpansionServices(compilation, semanticModel), targetDeclaration, diagnostics, cancellationToken);

    public static FreestandingMacroExpansionResult? ExpandFreestandingMacro(
        Compilation compilation, SemanticModel semanticModel, FreestandingMacroExpressionSyntax expression,
        DiagnosticBag diagnostics, CancellationToken cancellationToken = default, bool registerGeneratedSyntax = true)
        => ExpandFreestandingMacro(new SemanticModelMacroExpansionServices(compilation, semanticModel), expression, diagnostics, cancellationToken, registerGeneratedSyntax);

    public static FreestandingMacroExpansionResult? ExpandFreestandingMacro(
        Compilation compilation, SemanticModel semanticModel, FreestandingMacroMemberDeclarationSyntax member,
        DiagnosticBag diagnostics, CancellationToken cancellationToken = default)
        => ExpandFreestandingMacro(new SemanticModelMacroExpansionServices(compilation, semanticModel), member, diagnostics, cancellationToken);

    public static FreestandingMacroExpansionResult? ExpandFreestandingMacro(
        Compilation compilation, SemanticModel semanticModel, FreestandingMacroDeclarationSyntax declaration,
        DiagnosticBag diagnostics, CancellationToken cancellationToken = default)
        => ExpandFreestandingMacro(new SemanticModelMacroExpansionServices(compilation, semanticModel), declaration, diagnostics, cancellationToken);
}

internal sealed class SemanticModelMacroExpansionServices(Compilation compilation, SemanticModel semanticModel) : MacroExpansionServices
{
    public void RecordAttachedExpansionInvocation() => compilation.PerformanceInstrumentation.Macros.RecordAttachedExpansionInvocation();

    public void RecordFreestandingExpansionInvocation() => compilation.PerformanceInstrumentation.Macros.RecordFreestandingExpansionInvocation();

    public AttachedMacroContext CreateAttachedContext(DeclarationAttachmentSyntax attribute, SyntaxNode target, SyntaxNode current, CancellationToken cancellationToken)
        => new(compilation, semanticModel, attribute, target, current, cancellationToken);

    public TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken)
        => new(compilation, semanticModel, invocation, macro, cancellationToken);

    public FreestandingMacroContext CreateFreestandingContext(FreestandingMacroInvocation invocation, CancellationToken cancellationToken)
        => new(compilation, semanticModel, invocation, cancellationToken);

    public ImmutableArray<TypeSymbol> ResolveMacroTypeArguments(TypeSyntax name) => semanticModel.ResolveMacroTypeArguments(name);

    public void RegisterGeneratedSyntaxTree(SyntaxTree tree) => compilation.RegisterGeneratedSyntaxTree(tree, semanticModel);

    public bool TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous)
        => ((MacroResolutionServices)compilation).TryResolveAttachedMacro(context, name, out macro, out isAmbiguous);

    public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        => ((MacroResolutionServices)compilation).TryResolveFreestandingMacro(context, name, out macro, out isAmbiguous);

    public bool TryResolveLocalMacro(SyntaxNode context, string name, int arity, out MacroKind kind, out bool isAmbiguous)
        => ((MacroResolutionServices)compilation).TryResolveLocalMacro(context, name, arity, out kind, out isAmbiguous);
}
