using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Macros;

public sealed class MethodClauseMacroTests
{
    private const string Compact = """
        [MacroAlias("requires")]
        [MacroCarrier(MacroCarrierKinds.ExpressionHeader, MacroBodyRequirement.None)]
        public macro Requires(condition: ExpressionSyntax<bool>, on method: MethodDeclarationSyntax, context: AttachedMacroContext) {
            replace Guards.Prepend(context.CurrentDeclaration, condition.Syntax)
        }
        """;

    private const string Provider = """
        public class RequiresMacro : IMacroDefinition {
            val Name: string => "requires"
            val CarrierKinds: MacroCarrierKinds => MacroCarrierKinds.ExpressionHeader

            func Expand(condition: ExpressionSyntax<bool>, method: MethodDeclarationSyntax, context: AttachedMacroContext) -> MacroExpansionResult {
                return MacroExpansionResult.FromReplacement(Guards.Prepend(context.CurrentDeclaration, condition.Syntax))
            }
        }
        """;

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RequiresPlugin_EnforcesBothConditionsBeforeRunningBody(bool compact)
    {
        var reference = CompileRequires(compact);
        var tree = SyntaxTree.ParseText("""
            import OrderContracts.*

            class Orders {
                #[AddHandlingFee]
                public static func Place(quantity: int) -> int
                    requires! quantity > 0
                    requires! BelowLimit(quantity) { return quantity }

                private static func BelowLimit(value: int) -> bool { return value < 10 }
            }
            """);
        var compilation = Compilation.Create("Orders", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default)
            .AddMacroReferences(reference, new MacroReference(new AddHandlingFeeMacro()))
            .AddSyntaxTrees(tree);
        using var output = new MemoryStream();
        var emitted = compilation.Emit(output);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, TestMetadataReferences.Default);
        var place = loaded.Assembly.GetType("Orders", true)!.GetMethod("Place")!;
        Assert.Equal(6, place.Invoke(null, [5]));
        foreach (var invalid in new[] { 0, 10 })
            Assert.IsType<ArgumentException>(Assert.Throws<TargetInvocationException>(() => place.Invoke(null, [invalid])).InnerException);

        var clause = tree.GetRoot().DescendantNodes().OfType<MacroClauseSyntax>().First();
        var model = compilation.GetSemanticModel(tree);
        Assert.IsAssignableFrom<MacroSymbol>(model.GetSymbolInfo(clause.Name).Symbol);
        var quantity = clause.Carrier.Expression.DescendantNodes().OfType<IdentifierNameSyntax>().Single();
        Assert.IsAssignableFrom<ParameterSymbol>(model.GetSymbolInfo(quantity).Symbol);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TypedRequiresReportsErrorsOnAuthoredCondition(bool compact)
    {
        var reference = CompileRequires(compact);
        foreach (var (condition, id, markedText) in new[]
        {
            ("quantity + 1", "RAVM037", "quantity + 1"),
            ("quantity > true", "RAV0024", ">"),
            ("quantity > bodyLocal", "RAV0103", "bodyLocal")
        })
        {
            var tree = SyntaxTree.ParseText($$"""
                import OrderContracts.*
                class Orders {
                    func Place(quantity: int) requires! {{condition}} {
                        let bodyLocal = 5
                    }
                }
                """);
            var compilation = Compilation.Create("Orders", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
                .AddReferences(TestMetadataReferences.Default)
                .AddMacroReferences(reference)
                .AddSyntaxTrees(tree);
            var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
            Assert.Equal(id, error.Descriptor.Id);
            Assert.Same(tree, error.Location.SourceTree);
            Assert.Equal(tree.GetText().ToString().IndexOf(markedText, StringComparison.Ordinal), error.Location.SourceSpan.Start);
            Assert.Equal(markedText.Length, error.Location.SourceSpan.Length);
        }
    }

    private static MacroReference CompileRequires(bool compact)
    {
        var plugin = Compilation.Create("OrderContracts", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default)
            .AddSyntaxTreesWithLocalMacros(SyntaxTree.ParseText($$"""
                import Raven.CodeAnalysis.Macros.*
                import Raven.CodeAnalysis.Syntax.*
                import Raven.CodeAnalysis.Syntax.SyntaxFactory.*

                [assembly: RavenCompilerPlugin]

                namespace OrderContracts

                {{(compact ? Compact : Provider)}}

                public class Guards {
                    public static func Prepend(target: SyntaxNode, condition: ExpressionSyntax) -> MethodDeclarationSyntax {
                        if target is MethodDeclarationSyntax method && method.Body is BlockStatementSyntax body {
                            let failed = PrefixOperatorExpression(SyntaxKind.LogicalNotExpression, ExclamationToken, ParenthesizedExpression(condition))
                            let guard = IfStatement(failed, ParseStatement("throw System.ArgumentException()"))
                            return method.WithBody(body.WithStatements(body.Statements.Insert(0, guard)))
                        }
                        throw System.ArgumentException()
                    }
                }
                """));
        using var pluginImage = new MemoryStream();
        var built = plugin.Emit(pluginImage);
        Assert.True(built.Success, string.Join(Environment.NewLine, built.Diagnostics));

        return MacroReference.CreateFromImage(pluginImage.ToArray());
    }

    private sealed class AddHandlingFeeMacro : IMacroDefinition
    {
        public string Namespace => "";

        public MacroExpansionResult Expand(MethodDeclarationSyntax method)
        {
            var body = method.Body!.WithStatements(SyntaxFactory.List<StatementSyntax>(
                [SyntaxFactory.ParseStatement("return quantity + 1")]));
            return MacroExpansionResult.FromReplacement(method.WithBody(body));
        }
    }

    [Theory]
    [InlineData("missing", "RAVM010")]
    [InlineData("attributeOnly", "RAVM013")]
    public void ClauseResolutionReportsTheAuthoredName(string name, string expectedDiagnostic)
    {
        var tree = SyntaxTree.ParseText($"class Orders {{ func Place() {name}! true {{ }} }}");
        var compilation = Compilation.Create("InvalidClause", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default)
            .AddMacroReferences(new MacroReference(new AttributeOnlyMacro()))
            .AddSyntaxTrees(tree);

        var clause = tree.GetRoot().DescendantNodes().OfType<MacroClauseSyntax>().Single();
        var diagnostic = Assert.Single(compilation.GetDiagnostics(), item => item.Descriptor.Id == expectedDiagnostic);
        Assert.Equal(clause.Name.Span, diagnostic.Location.SourceSpan);
    }

    private sealed class AttributeOnlyMacro : IMacroDefinition
    {
        public string Namespace => "";
        public string Name => "attributeOnly";

        public MacroExpansionResult Expand(MethodDeclarationSyntax method) => MacroExpansionResult.Empty;
    }

    [Theory]
    [InlineData("Generate!()")]
    [InlineData("Generate! { items }")]
    public void BodylessMethodCanPrecedeAnIndependentMemberMacro(string invocation)
    {
        var tree = SyntaxTree.ParseText($"interface Orders {{ func Place()\n{invocation}\n}}");
        var members = tree.GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single().Members;
        Assert.Empty(Assert.IsType<MethodDeclarationSyntax>(members[0]).MacroClauses);
        Assert.IsType<FreestandingMacroMemberDeclarationSyntax>(members[1]);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("requires ! qty > 0")]
    [InlineData("requires/* gap */! qty > 0")]
    [InlineData("Checks.requires ! qty > 0")]
    public void SeparatedBangDoesNotStartMethodClause(string clause)
    {
        var tree = SyntaxTree.ParseText($"class Orders {{ func Place(qty: int) {clause} {{ return }} }}");
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().First();
        Assert.Empty(method.MacroClauses);
    }

    [Theory]
    [InlineData("unknown! qty > 0")]
    [InlineData("unknown!")]
    [InlineData("unknown! qty >")]
    public void MethodBodyBelongsToMethodDuringRecovery(string clause)
    {
        var tree = SyntaxTree.ParseText($"class Orders {{ func Place(qty: int) {clause} {{ return }} }}");
        var method = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        Assert.Equal("unknown", Assert.Single(method.MacroClauses).Name.ToString());
        Assert.IsType<ReturnStatementSyntax>(Assert.Single(method.Body!.Statements));
    }
}
