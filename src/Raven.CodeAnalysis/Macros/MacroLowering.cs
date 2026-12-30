using System.Text;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

internal static partial class MacroLowering
{
    public static SyntaxTree Lower(
        SyntaxTree syntaxTree,
        MacroLoweringServices services)
    {
        var macroDeclarations = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<MacroDeclarationSyntax>()
            .Cast<SyntaxNode>();
        var methodShapedClasses = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<ClassDeclarationSyntax>()
            .Where(LocalMacroSyntaxClassifier.IsMethodShapedMacroClass)
            .Cast<SyntaxNode>();
        var declarations = macroDeclarations
            .Concat(methodShapedClasses)
            .OrderByDescending(static declaration => declaration.Span.Start)
            .ToArray();
        if (declarations.Length == 0)
            return syntaxTree;

        var source = syntaxTree.GetText()!.ToString();
        var lowered = new StringBuilder(source);
        foreach (var declaration in declarations)
        {
            lowered.Remove(declaration.Span.Start, declaration.Span.Length);
            lowered.Insert(
                declaration.Span.Start,
                declaration switch
                {
                    MacroDeclarationSyntax macro => MacroDeclarationLowering.Lower(source, macro, services),
                    ClassDeclarationSyntax methodClass => MacroMethodLowering.Lower(source, methodClass, services),
                    _ => throw new InvalidOperationException(),
                });
        }

        return SyntaxTree.ParseText(
            SourceText.From(lowered.ToString(), syntaxTree.Encoding),
            syntaxTree.Options,
            syntaxTree.FilePath);
    }

    internal static string? GetMacroAlias(MacroDeclarationSyntax declaration)
        => MacroLoweringSyntax.GetMacroAlias(declaration);

    internal static (string CarrierKinds, string? BodyRequirement)? GetMacroCarrier(MacroDeclarationSyntax declaration)
        => MacroLoweringSyntax.GetMacroCarrier(declaration);
}
