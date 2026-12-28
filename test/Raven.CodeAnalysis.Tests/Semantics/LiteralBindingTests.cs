using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

public sealed class LiteralBindingTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("'a")]
    [InlineData("'")]
    [InlineData("''")]
    public void UnterminatedCharactersDoNotBindAsStringsOrRepeatTheLexerError(string source)
    {
        var syntax = Parse(source);
        Assert.Contains(syntax.GetDiagnostics(), d => d.Id == CompilerDiagnostics.UnterminatedCharacterLiteral.Id);
        var host = new Services();
        Assert.IsType<BoundErrorExpression>(LiteralBinding.Bind(host, syntax));
        Assert.True(host.Diagnostics.IsEmpty);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void OnlyNullRequestsAContextualConversion()
    {
        var host = new Services();
        var target = host.Compilation.GetSpecialType(SpecialType.System_String).GetNullableType();
        host.Target = target;

        foreach (var source in new[] { "42", "3.14", "true", "false", "'a'", "\"text\"", "\"text\"u8" })
            Assert.IsNotType<BoundErrorExpression>(LiteralBinding.Bind(host, Parse(source)));

        Assert.Equal(0, host.TargetRequests);
        var literal = Assert.IsType<BoundLiteralExpression>(LiteralBinding.Bind(host, Parse("null")));
        Assert.Same(target, literal.ConvertedType);
        host.Target = host.Compilation.GetSpecialType(SpecialType.System_Int32);
        Assert.Null(Assert.IsType<BoundLiteralExpression>(LiteralBinding.Bind(host, Parse("null"))).ConvertedType);
        Assert.Equal(2, host.TargetRequests);
        Assert.True(host.Diagnostics.IsEmpty);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetCharacterValidationDistinguishesCodeUnitsFromScalars()
    {
        var units = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var scalars = units.WithUnicodeScalarChar(true);
        var face = new Rune(0x1F600);
        Assert.True(LiteralBinding.IsValidCharacter('\uD800', units));
        Assert.False(LiteralBinding.IsValidCharacter('\uD800', scalars));
        Assert.False(LiteralBinding.IsValidCharacter(face, units));
        Assert.True(LiteralBinding.IsValidCharacter(face, scalars));
        Assert.False(LiteralBinding.IsValidCharacter(new GraphemeLiteralValue("e\u0301"), scalars));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrCharacterRequiresOneWellFormedGrapheme()
    {
        var options = CompilationOptions.NeoCLR;
        Assert.True(LiteralBinding.IsValidCharacter(new Rune(0x1F600), options));
        Assert.True(LiteralBinding.IsValidCharacter(new GraphemeLiteralValue("e\u0301"), options));
        Assert.True(LiteralBinding.IsValidCharacter(new GraphemeLiteralValue("👩‍💻"), options));
        Assert.False(LiteralBinding.IsValidCharacter('\uD800', options));
        foreach (var text in new[] { "", "ab", "\uDC00", "\uD800\u0301" })
            Assert.False(LiteralBinding.IsValidCharacter(new GraphemeLiteralValue(text), options));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void AsciiDiagnosticPreservesTheFirstNonAsciiScalar()
    {
        var host = new Services();
        var error = Assert.IsType<BoundErrorExpression>(LiteralBinding.Bind(host, Parse("\"ab😀é\"ascii")));
        var diagnostic = Assert.Single(host.Diagnostics.AsEnumerable());
        Assert.Equal(CompilerDiagnostics.EncodedStringLiteralAsciiOutOfRange.Id, diagnostic.Id);
        Assert.Contains("😀", diagnostic.GetMessage());
        Assert.Equal(SpecialType.System_Byte, Assert.IsAssignableFrom<ArrayTypeSymbol>(error.Type).ElementType.SpecialType);
    }

    private static LiteralExpressionSyntax Parse(string literal) =>
        SyntaxTree.ParseText("let value = " + literal).GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();

    private sealed class Services : LiteralBindingServices
    {
        public Compilation Compilation { get; } = Compilation.Create("Literals", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        public DiagnosticBag Diagnostics { get; } = new();
        public TypeSymbol? Target { get; set; }
        public int TargetRequests { get; private set; }

        public TypeSymbol? LiteralTarget(ExpressionSyntax syntax)
        {
            TargetRequests++;
            return Target;
        }

        public TypeSymbol ResolveDefaultType(TypeSyntax syntax) => throw new NotSupportedException();

        public bool InvalidDefaultReturn(TypeSymbol type, BoundExpression expression, DefaultExpressionSyntax syntax) =>
            throw new NotSupportedException();
    }
}
