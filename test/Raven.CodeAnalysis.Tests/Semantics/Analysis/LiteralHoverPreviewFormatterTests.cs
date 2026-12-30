using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Semantics.Analysis;

[Trait("Target", "Shared")]
public sealed class LiteralHoverPreviewFormatterTests
{
    [Theory]
    [InlineData("123", "123: int")]
    [InlineData("true", "true: bool")]
    [InlineData("1.50", "1.50: double = 1.5")]
    [InlineData("'\\n'", "'\\n': char")]
    [InlineData("\"a\\\"b\\t\"", "\"a\\\"b\\t\": string")]
    public void LiteralPreviewPreservesSourceAndSpan(string literal, string expected)
    {
        var (model, token) = CreateModelAndSingleLiteralToken("let value = " + literal);
        Assert.True(LiteralHoverPreviewFormatter.TryCreatePreview(model, token, out var preview, out var span));
        Assert.Equal(expected, preview);
        Assert.Equal(token.Span, span);
    }

    [Fact]
    public void NonLiteralClearsBothOutputs()
    {
        var tree = SyntaxTree.ParseText("let value = 42");
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default);
        var token = tree.GetRoot().FindToken(4);
        Assert.Equal("value", token.Text);
        Assert.False(LiteralHoverPreviewFormatter.TryCreatePreview(compilation.GetSemanticModel(tree), token, out var preview, out var span));
        Assert.Empty(preview);
        Assert.Equal(default, span);
    }

    [Fact]
    public void TryCreatePreview_BinaryLiteral_ShowsEvaluatedValue()
    {
        var (semanticModel, token) = CreateModelAndSingleLiteralToken("let x = 0b101");

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(semanticModel, token, out var preview, out _);

        Assert.True(success);
        Assert.Equal("0b101: int = 5", preview);
    }

    [Fact]
    public void TryCreatePreview_HexLiteral_ShowsEvaluatedValue()
    {
        var (semanticModel, token) = CreateModelAndSingleLiteralToken("let x = 0x1F");

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(semanticModel, token, out var preview, out _);

        Assert.True(success, $"token={token.Kind} parent={token.Parent?.GetType().Name} text={token.Text}");
        Assert.Equal("0x1F: int = 31", preview);
    }

    [Fact]
    public void TryCreatePreview_StringLiteral_ShowsEscapedDecodedPreview()
    {
        var (semanticModel, token) = CreateModelAndSingleLiteralToken("let text = \"A\\nB\"");

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(semanticModel, token, out var preview, out _);

        Assert.True(success);
        Assert.Equal("\"A\\nB\": string", preview);
    }

    [Fact]
    public void TryCreatePreview_EncodedStringLiteral_ShowsEncodingSuffix()
    {
        var (semanticModel, token) = CreateModelAndSingleLiteralToken("let text = \"Hej\"u8");

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(semanticModel, token, out var preview, out _);

        Assert.True(success);
        Assert.Contains("(utf8)", preview);
        Assert.Contains("\"Hej\"", preview);
    }

    [Fact]
    public void TryCreatePreview_AttachedMacroInitializer_UsesExpandedInitializerBinding()
    {
        const string code = """
class CounterViewModel {
    #[Observable]
    var Count: int = 0
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default)
            .AddMacroReferences(new MacroReference(new ObservableMacro()));

        var semanticModel = compilation.GetSemanticModel(syntaxTree);
        var token = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<LiteralExpressionSyntax>()
            .Select(static literal => literal.Token)
            .Single();

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(semanticModel, token, out var preview, out _);

        Assert.True(success);
        Assert.Equal("0: int", preview);
    }

    [Fact]
    public void TryCreatePreview_DefaultParameterValue_ShowsTypedDefault()
    {
        const string code = """
func Do(no: int = default) -> unit { }
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var semanticModel = compilation.GetSemanticModel(syntaxTree);
        var defaultExpression = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<DefaultExpressionSyntax>()
            .Single();
        var token = syntaxTree.GetRoot().FindToken(defaultExpression.Span.Start);
        Assert.Equal(SyntaxKind.DefaultKeyword, token.Kind);

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(
            semanticModel,
            token,
            out var preview,
            out var span);

        Assert.True(success);
        Assert.Equal("default(int) = 0", preview);
        Assert.Equal(defaultExpression.Span, span);
    }

    [Fact]
    public void TryCreatePreview_BooleanDefault_ShowsFalseValue()
    {
        const string code = """
let flag: bool = default
""";

        var (semanticModel, token, defaultExpression) = CreateDefaultPreviewModel(code);

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(
            semanticModel,
            token,
            out var preview,
            out var span);

        Assert.True(success);
        Assert.Equal("default(bool) = false", preview);
        Assert.Equal(defaultExpression.Span, span);
    }

    [Fact]
    public void TryCreatePreview_DoubleDefault_ShowsZeroValue()
    {
        const string code = """
let amount: double = default
""";

        var (semanticModel, token, defaultExpression) = CreateDefaultPreviewModel(code);

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(
            semanticModel,
            token,
            out var preview,
            out var span);

        Assert.True(success);
        Assert.Equal("default(double) = 0.0", preview);
        Assert.Equal(defaultExpression.Span, span);
    }

    [Fact]
    public void TryCreatePreview_StructDefault_KeepsDefaultExpression()
    {
        const string code = """
struct Point {
    val X: int
}

let point: Point = default
""";

        var (semanticModel, token, defaultExpression) = CreateDefaultPreviewModel(code);

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(
            semanticModel,
            token,
            out var preview,
            out var span);

        Assert.True(success);
        Assert.Equal("default(Point)", preview);
        Assert.Equal(defaultExpression.Span, span);
    }

    [Fact]
    public void TryCreatePreview_NullableReferenceDefault_ShowsNullValue()
    {
        const string code = """
import System.*

let resource: IDisposable? = default
""";

        var (semanticModel, token, defaultExpression) = CreateDefaultPreviewModel(code);

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(
            semanticModel,
            token,
            out var preview,
            out var span);

        Assert.True(success);
        Assert.Equal("default(IDisposable?) = null", preview);
        Assert.Equal(defaultExpression.Span, span);
    }

    [Fact]
    public void TryCreatePreview_NullableValueTypeDefault_ShowsNullValue()
    {
        const string code = """
let maybe: int? = default
""";

        var (semanticModel, token, defaultExpression) = CreateDefaultPreviewModel(code);

        var success = LiteralHoverPreviewFormatter.TryCreatePreview(
            semanticModel,
            token,
            out var preview,
            out var span);

        Assert.True(success);
        Assert.Equal("default(int?) = null", preview);
        Assert.Equal(defaultExpression.Span, span);
    }

    private static (SemanticModel semanticModel, SyntaxToken token) CreateModelAndSingleLiteralToken(string code)
    {
        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var semanticModel = compilation.GetSemanticModel(syntaxTree);
        var token = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<LiteralExpressionSyntax>()
            .Select(static literal => literal.Token)
            .Single();

        return (semanticModel, token);
    }

    private static (SemanticModel semanticModel, SyntaxToken token, DefaultExpressionSyntax defaultExpression) CreateDefaultPreviewModel(string code)
    {
        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var semanticModel = compilation.GetSemanticModel(syntaxTree);
        var defaultExpression = syntaxTree.GetRoot()
            .DescendantNodes()
            .OfType<DefaultExpressionSyntax>()
            .Single();
        var token = syntaxTree.GetRoot().FindToken(defaultExpression.Span.Start);
        Assert.Equal(SyntaxKind.DefaultKeyword, token.Kind);

        return (semanticModel, token, defaultExpression);
    }

    private sealed class ObservableMacro : IMacroDefinition
    {
        public string Name => "Observable";
        public MacroKind Kind => MacroKind.AttachedDeclaration;
        public MacroTarget Targets => MacroTarget.Property;

        public MacroExpansionResult Expand(AttachedMacroContext context)
        {
            var property = (PropertyDeclarationSyntax)context.TargetDeclaration;
            var backingFieldName = "_" + property.Identifier.ValueText;

            var backingField = SyntaxFactory.StoredPropertyDeclaration(
                SyntaxFactory.List<AttributeListSyntax>(),
                SyntaxFactory.TokenList(SyntaxFactory.Token(SyntaxKind.PrivateKeyword)),
                SyntaxFactory.Token(SyntaxKind.VarKeyword),
                SyntaxFactory.Identifier(backingFieldName),
                property.Type,
                property.Initializer);

            var replacement = property
                .WithAttributeLists(SyntaxFactory.List<AttributeListSyntax>())
                .WithAccessorList(SyntaxFactory.AccessorList(
                    SyntaxFactory.List<AccessorDeclarationSyntax>(
                    [
                        SyntaxFactory.AccessorDeclaration(
                            SyntaxKind.GetAccessorDeclaration,
                            SyntaxFactory.List<AttributeListSyntax>(),
                            SyntaxFactory.TokenList(),
                            SyntaxFactory.Token(SyntaxKind.GetKeyword),
                            SyntaxFactory.ArrowExpressionClause(SyntaxFactory.IdentifierName(backingFieldName))),
                        SyntaxFactory.AccessorDeclaration(
                            SyntaxKind.SetAccessorDeclaration,
                            SyntaxFactory.List<AttributeListSyntax>(),
                            SyntaxFactory.TokenList(),
                            SyntaxFactory.Token(SyntaxKind.SetKeyword),
                            SyntaxFactory.BlockStatement(SyntaxFactory.List<StatementSyntax>()))
                    ])))
                .WithExpressionBody(null)
                .WithInitializer(null)
                .WithTerminatorToken(SyntaxFactory.Token(SyntaxKind.None));

            return new MacroExpansionResult
            {
                IntroducedMembers = [backingField],
                ReplacementDeclaration = replacement
            };
        }
    }
}
