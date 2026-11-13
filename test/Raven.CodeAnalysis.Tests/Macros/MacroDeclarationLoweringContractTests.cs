using System.Collections.Immutable;
using System.Text;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroDeclarationLoweringContractTests
{
    [Fact]
    public void EmptyDeclarationCreatesOneExecutorWithFinalResult()
    {
        var output = Lower("namespace Example { macro Build() {} }");
        Assert.Contains("class BuildMacro : Raven.CodeAnalysis.Macros.IMacroExecutor", output);
        Assert.Contains("val Namespace: string => \"Example\"", output);
        Assert.Contains("val Name: string => \"Build\"", output);
        Assert.Contains("MacroApplicationKind.Freestanding", output);
        Assert.Contains("BuildFreestanding()", output);
        Assert.Single(ParseClass(output).Members.OfType<MethodDeclarationSyntax>());
    }

    [Theory]
    [InlineData("keywords", "IMacroKeywordProvider", "Keywords")]
    [InlineData("highlighting", "IMacroTokenClassifier", "ClassifyToken")]
    [InlineData("completion", "IMacroCompletionProvider", "GetCompletions")]
    [InlineData("projection", "IMacroEmbeddedLanguageProvider", "GetEmbeddedLanguageProjection")]
    public void CapabilitiesForwardToAuthoredHandlers(string keyword, string contract, string method)
    {
        var output = Lower($"macro Show() {keyword} by Handler\n{{}}");
        Assert.Contains(contract, output);
        Assert.Contains(ParseClass(output).Members, member => member switch
        {
            MethodDeclarationSyntax function => function.Identifier.ValueText == method,
            PropertyDeclarationSyntax property => property.Identifier.ValueText == method,
            _ => false
        });
        Assert.Contains("Handler(", output);
        ParseClass(output);
    }

    [Fact]
    public void AliasCarrierAndGenericMetadataSurviveLowering()
    {
        var output = Lower("[MacroAlias(\"alias\")][MacroCarrier(Carrier, Required)] macro Build<T>() {}");
        Assert.Contains("MacroExecutorTypeParameter(\"T\", 0)", output);
        Assert.Contains("val Alias: string? => \"alias\"", output);
        Assert.Contains("MacroCarrierKinds => Carrier", output);
        Assert.Contains("MacroBodyRequirement => Required", output);
        Assert.Null(ParseClass(output).TypeParameterList);
    }

    [Fact]
    public void TrailingExpansionContributesOneReturnAndReservesAuthoredNames()
    {
        var output = Lower("macro Build() { let __macroContext = 1\n expand node }");
        Assert.Contains("let __macroContext1 =", output);
        var body = ParseClass(output).Members.OfType<MethodDeclarationSyntax>().Single().Body!;
        Assert.Single(body.DescendantNodes().OfType<ReturnStatementSyntax>());
        Assert.Contains(".Expand(node)", output);
    }

    [Fact]
    public void SemanticMetadataControlsVisibilityAndInvocationTargets()
    {
        var symbol = Symbol();
        var output = Lower("macro Build() {}", symbol);
        Assert.Contains("public class BuildMacro", output);
        Assert.Contains("MacroInvocationTargets.Expression | Raven.CodeAnalysis.Macros.MacroInvocationTargets.Statement", output);
    }

    [Fact]
    public void CoordinatorPreservesUnchangedTreeIdentity()
    {
        var tree = SyntaxTree.ParseText("class Ordinary {}", path: "ordinary.rvn");
        Assert.Same(tree, MacroLowering.Lower(tree, new Services(null)));
    }

    [Fact]
    public void CoordinatorReplacesDeclarationsInSourceOrderAndPreservesTreeSettings()
    {
        var tree = SyntaxTree.ParseText("namespace Example { macro First() {}\nmacro Second() {}\nclass MethodMacro : IMacroDefinition { func Expand() -> ExpressionSyntax => node }\nclass Ordinary {} }", path: "macros.rvn", encoding: Encoding.UTF8);
        var result = MacroLowering.Lower(tree, new Services(null));
        Assert.Empty(result.GetDiagnostics());
        Assert.Equal(tree.FilePath, result.FilePath);
        Assert.Equal(tree.Encoding, result.Encoding);
        Assert.Equal(tree.Options.Kind, result.Options.Kind);
        Assert.Equal(tree.Options.DocumentationMode, result.Options.DocumentationMode);
        Assert.Equal(tree.Options.DocumentationFormat, result.Options.DocumentationFormat);
        Assert.Equal(tree.Options.PreprocessorSymbolNames, result.Options.PreprocessorSymbolNames);
        Assert.Equal(tree.Options.Features, result.Options.Features);
        Assert.Equal(tree.Options.EnableCharKeyword, result.Options.EnableCharKeyword);
        Assert.Empty(result.GetRoot().DescendantNodes().OfType<MacroDeclarationSyntax>());
        Assert.Equal(new[] { "FirstMacro", "SecondMacro", "MethodMacro", "Ordinary" }, result.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Select(node => node.Identifier.ValueText));
    }

    [Theory]
    [InlineData(false, "GetArgument<int>(0, \"value\")", true)]
    [InlineData(true, "GetArgumentOrDefault<int>(0, \"value\", 7)", false)]
    public void SemanticParameterBindingsRetainDefaultsAndRequiredness(bool hasDefault, string accessor, bool required)
    {
        var symbol = Symbol();
        var parameter = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        var type = MetadataSymbolFixture.Make<TypeSymbol>(SymbolKind.Type, "Int32", TypeKind.Struct);
        MetadataSymbolFixture.Set(parameter, "get_Type", type);
        MetadataSymbolFixture.Set(parameter, "get_MacroRole", MacroParameterRole.Value);
        MetadataSymbolFixture.Set(symbol, "get_Parameters", ImmutableArray.Create(parameter));
        MetadataSymbolFixture.Set(symbol, "get_ParameterBindings", ImmutableArray.Create(new MacroParameterBinding(parameter, MacroParameterSource.Value, 0, 0)));
        var suffix = hasDefault ? " = 7" : "";
        var output = Lower($"macro Build(value: int{suffix}) {{}}", symbol);
        Assert.Contains(accessor, output);
        Assert.Contains($"MacroParameterSource.Value, 0, 0, {required.ToString().ToLowerInvariant()}", output);
        Assert.Contains("val AcceptsArguments: bool => true", output);
    }

    [Fact]
    public void AttachedSyntaxFallbackSelectsAttachedContextAndResult()
    {
        var output = Lower("macro Decorate(on target: ClassDeclarationSyntax) {}");
        Assert.Contains("MacroApplicationKind.Attached", output);
        Assert.Contains("GetContext<Raven.CodeAnalysis.Macros.AttachedMacroContext>()", output);
        Assert.Contains("BuildAttached()", output);
        Assert.DoesNotContain("val InvocationTargets:", output);
        ParseClass(output);
    }

    [Fact]
    public void PresentAttachedParameterBindsTargetInsteadOfInvocationArgument()
    {
        var symbol = Symbol();
        var parameter = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "target");
        var type = MetadataSymbolFixture.Make<TypeSymbol>(SymbolKind.Type, "ClassDeclarationSyntax", TypeKind.Class);
        MetadataSymbolFixture.Set(parameter, "get_Type", type);
        MetadataSymbolFixture.Set(parameter, "get_MacroRole", MacroParameterRole.AttachedTarget);
        MetadataSymbolFixture.Set(symbol, "get_ApplicationKind", MacroApplicationKind.Attached);
        MetadataSymbolFixture.Set(symbol, "get_Targets", MacroTarget.Type);
        MetadataSymbolFixture.Set(symbol, "get_Parameters", ImmutableArray.Create(parameter));
        MetadataSymbolFixture.Set(symbol, "get_ParameterBindings", ImmutableArray.Create(new MacroParameterBinding(parameter, MacroParameterSource.AttachedTarget, 0, null)));
        var output = Lower("macro Decorate(on target: ClassDeclarationSyntax) {}", symbol);
        Assert.Contains("MacroParameterSource.AttachedTarget, 0, -1, false", output);
        Assert.Contains("__macroContext.CurrentDeclaration", output);
        Assert.DoesNotContain(".GetArgument<", output);
        Assert.DoesNotContain("val AcceptsArguments:", output);
        ParseClass(output);
    }

    private static MacroDeclarationSymbol Symbol()
    {
        var symbol = MetadataSymbolFixture.Make<MacroDeclarationSymbol>(SymbolKind.Macro, "Build");
        MetadataSymbolFixture.Set(symbol, "get_ApplicationKind", MacroApplicationKind.Freestanding);
        MetadataSymbolFixture.Set(symbol, "get_DeclaredAccessibility", Accessibility.Public);
        MetadataSymbolFixture.Set(symbol, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        MetadataSymbolFixture.Set(symbol, "get_ParameterBindings", ImmutableArray<MacroParameterBinding>.Empty);
        MetadataSymbolFixture.Set(symbol, "get_InvocationTargets", MacroInvocationTargets.Expression | MacroInvocationTargets.Statement);
        MetadataSymbolFixture.Set(symbol, "get_ReturnType", null);
        MetadataSymbolFixture.Set(symbol, "GetDocumentationComment", null);
        return symbol;
    }

    private static string Lower(string source, Symbol? symbol = null)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return MacroDeclarationLowering.Lower(source, tree.GetRoot().DescendantNodes().OfType<MacroDeclarationSyntax>().Single(), new Services(symbol));
    }

    private static ClassDeclarationSyntax ParseClass(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
    }

    private sealed class Services(Symbol? symbol) : MacroLoweringServices
    {
        public Symbol? GetDeclaredSymbol(SyntaxNode declaration) => symbol;
    }
}
