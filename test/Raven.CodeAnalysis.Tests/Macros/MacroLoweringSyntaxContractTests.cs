using System.Text;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroLoweringSyntaxContractTests
{
    [Theory]
    [InlineData("[MacroAlias(\"ui\")]", "ui")]
    [InlineData("[Example.MacroAliasAttribute(\"ui\")]", "ui")]
    [InlineData("[MacroAlias(\" \")][MacroAlias(\"next\")]", "next")]
    [InlineData("[MacroAlias(1)]", null)]
    [InlineData("[Other(\"ui\")]", null)]
    [InlineData("[MacroAlias(\"a\", \"b\")]", null)]
    public void AliasRequiresOneNonblankStringAndSkipsUnrelatedAttributes(string attributes, string? expected)
        => Assert.Equal(expected, MacroLoweringSyntax.GetMacroAlias(Declaration(attributes + " macro M() {}")));

    [Theory]
    [InlineData("[MacroCarrier(A)]", "A", null)]
    [InlineData("[Example.MacroCarrierAttribute(A | B, Required)]", "A | B", "Required")]
    [InlineData("[MacroCarrier()]", null, null)]
    [InlineData("[MacroCarrier(A, B, C)]", null, null)]
    public void CarrierPreservesAuthoredExpressions(string attributes, string? carrier, string? body)
    {
        var result = MacroLoweringSyntax.GetMacroCarrier(Declaration(attributes + " macro M() {}"));
        if (carrier is null) Assert.Null(result);
        else
        {
            Assert.NotNull(result);
            Assert.Equal(carrier, result.Value.CarrierKinds);
            Assert.Equal(body, result.Value.BodyRequirement);
        }
    }

    [Fact]
    public void GeneratedNamesAreReservedAndNamespaceOrderIsOuterToInner()
    {
        var names = new HashSet<string>(StringComparer.Ordinal) { "temp", "temp1", "Temp2" };
        Assert.Equal("temp2", MacroLoweringSyntax.AllocateGeneratedName(names, "temp"));
        Assert.Equal("temp3", MacroLoweringSyntax.AllocateGeneratedName(names, "temp"));
        Assert.Contains("temp3", names);
        Assert.Equal("Outer.Inner", MacroLoweringSyntax.GetDeclaredNamespace(Declaration("namespace Outer { namespace Inner { macro M() {} } }")));
    }

    [Theory]
    [InlineData("quotes \" slash \\ dollar $ tab\t line\r\n")]
    [InlineData("plain text")]
    public void EscapingRoundTripsThroughRavenStringSyntax(string value)
    {
        var escaped = MacroLoweringSyntax.EscapeString(value);
        var literal = Assert.IsType<LiteralExpressionSyntax>(SyntaxFactory.ParseExpression("\"" + escaped + "\""));
        Assert.Equal(value, literal.Token.ValueText);
        Assert.Empty(literal.GetDiagnostics());
    }

    [Theory]
    [InlineData("keywords", "IMacroKeywordProvider", "Keywords")]
    [InlineData("tokens", "IMacroTokenStreamProvider", "CreateTokenStream")]
    [InlineData("tokenKinds", "IMacroTokenKindProvider", "GetTokenKindName")]
    [InlineData("highlighting", "IMacroTokenClassifier", "ClassifyToken")]
    [InlineData("fragments", "IMacroFragmentProvider", "GetFragmentRegions")]
    [InlineData("symbols", "IMacroTokenSymbolProvider", "GetTokenSymbol")]
    [InlineData("completion", "IMacroCompletionProvider", "GetCompletions")]
    [InlineData("projection", "IMacroEmbeddedLanguageProvider", "GetEmbeddedLanguageProjection")]
    public void CapabilityForwardersPreserveInterfaceAndHandler(string capability, string interfaceName, string memberName)
    {
        Assert.Equal("Raven.CodeAnalysis.Macros." + interfaceName, MacroLoweringSyntax.GetCapabilityInterface(capability));
        var builder = new StringBuilder();
        MacroLoweringSyntax.AppendCapabilityForwarder(builder, capability, "Handlers.Handle");
        var tree = SyntaxTree.ParseText("class Provider {\n" + builder + "}");
        Assert.Empty(tree.GetDiagnostics());
        Assert.Contains(memberName, builder.ToString());
        Assert.Contains("Handlers.Handle(", builder.ToString());
    }

    [Fact]
    public void UnknownCapabilityIsAnExplicitInvariantFailure()
    {
        Assert.Throws<InvalidOperationException>(() => MacroLoweringSyntax.GetCapabilityInterface("unknown"));
        Assert.Throws<InvalidOperationException>(() => MacroLoweringSyntax.AppendCapabilityForwarder(new(), "unknown", "Handler"));
        Assert.Throws<InvalidOperationException>(() => MacroLoweringSyntax.GetContributionMethod("unknown"));
    }

    [Theory]
    [InlineData("expand", "Expand", true)]
    [InlineData("replace", "Replace", false)]
    [InlineData("introduce", "Introduce", false)]
    [InlineData("fragment", "Fragment", false)]
    [InlineData("token", "Token", false)]
    public void StatementContributionsPreserveExpressionAndTerminalReturn(string keyword, string method, bool terminal)
    {
        var source = "macro M() {\n    " + keyword + " Produce(1)\n}";
        var declaration = Declaration(source);
        var builder = new StringBuilder();
        MacroLoweringSyntax.AppendLoweredBody(builder, source, declaration, "results", "BuildFreestanding", "Freestanding");
        Assert.Contains("results." + method + "(Produce(1))", builder.ToString());
        Assert.Equal(terminal, builder.ToString().Contains("return Raven.CodeAnalysis.Macros.MacroExecutionResult.Freestanding(results.BuildFreestanding())", StringComparison.Ordinal));
        Assert.Equal(terminal, MacroLoweringSyntax.EndsWithExpand(declaration));
        Assert.Empty(SyntaxTree.ParseText("func Expand() {\n" + builder + "}").GetDiagnostics());
    }

    [Theory]
    [InlineData("macro M() => expand Produce(1)", "Expand")]
    [InlineData("macro M() => Produce(1)", "Expand")]
    [InlineData("macro M() => replace Produce(1)", "Replace")]
    public void ExpressionBodiesRetainContributionKind(string source, string method)
    {
        var builder = new StringBuilder();
        MacroLoweringSyntax.AppendLoweredBody(builder, source, Declaration(source), "results", "BuildAttached", "Attached");
        Assert.Contains("results." + method + "(Produce(1))", builder.ToString());
    }

    [Fact]
    public void NestedExpansionExpressionBecomesBlockWithTerminalReturn()
    {
        const string source = "macro M() { let result = expand Produce(1) }";
        var declaration = Declaration(source);
        Assert.Single(declaration.DescendantNodes().OfType<MacroExpansionExpressionSyntax>());
        var builder = new StringBuilder();
        MacroLoweringSyntax.AppendLoweredBody(builder, source, declaration, "results", "BuildFreestanding", "Freestanding");
        Assert.Contains("let result = { results.Expand(Produce(1)); return Raven.CodeAnalysis.Macros.MacroExecutionResult.Freestanding(results.BuildFreestanding()) }", builder.ToString());
        Assert.Empty(SyntaxTree.ParseText("func Expand() {" + builder + "}").GetDiagnostics());
    }

    [Fact]
    public void MultipleContributionsRewriteFromRightToLeftWithoutChangingOrdinaryStatements()
    {
        const string source = "macro M() {\n    let item = Produce()\n    introduce item\n    expand item\n}";
        var builder = new StringBuilder();
        MacroLoweringSyntax.AppendLoweredBody(builder, source, Declaration(source), "results", "BuildAttached", "Attached");
        Assert.Contains("let item = Produce()", builder.ToString());
        Assert.Contains("results.Introduce(item)", builder.ToString());
        Assert.Contains("results.Expand(item)", builder.ToString());
        Assert.Contains("MacroExecutionResult.Attached(results.BuildAttached())", builder.ToString());
    }

    [Fact]
    public void TypeErasureOnlyRewritesMatchingIdentifierTokens()
    {
        const string source = "class Host { func Read(value: T) -> T { log(\"T\"); return value } }";
        var type = SyntaxTree.ParseText(source).GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var lowered = MacroLoweringSyntax.EraseTypeParameters(source, type.Members.Single(), new HashSet<string> { "T" });
        Assert.Equal("func Read(value: object) -> object { log(\"T\"); return value }", lowered);
        Assert.True(MacroLoweringSyntax.HasDeclaredMember(type, "Read"));
        Assert.False(MacroLoweringSyntax.HasDeclaredMember(type, "Name"));
        Assert.True(MacroLoweringSyntax.IsInterfaceNamed(SyntaxFactory.ParseType("Example.IMacroDefinition"), "IMacroDefinition"));
    }

    [Fact]
    public void TargetBindingUsesAuthoredTypeAndExplicitFailureReturn()
    {
        var parameter = Declaration("macro M(target: CustomNode) {}").ParameterList.Parameters.Single();
        var builder = new StringBuilder();
        MacroLoweringSyntax.AppendTargetBinding(builder, parameter, "Result", "Attached", "context");
        Assert.Contains("let target: CustomNode = context.CurrentDeclaration else {", builder.ToString());
        Assert.Contains("return Raven.CodeAnalysis.Macros.MacroExecutionResult.Attached(Result.Empty)", builder.ToString());
    }

    [Theory]
    [InlineData(MacroInvocationTargets.None, "Raven.CodeAnalysis.Macros.MacroInvocationTargets.None")]
    [InlineData(MacroInvocationTargets.Expression | MacroInvocationTargets.Type, "Raven.CodeAnalysis.Macros.MacroInvocationTargets.Expression | Raven.CodeAnalysis.Macros.MacroInvocationTargets.Type")]
    public void TargetFlagsUseIndividualNamedBits(MacroInvocationTargets targets, string expected)
        => Assert.Equal(expected, MacroLoweringSyntax.GetInvocationTargetsExpression(targets));

    private static MacroDeclarationSyntax Declaration(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<MacroDeclarationSyntax>().Single();
    }
}
