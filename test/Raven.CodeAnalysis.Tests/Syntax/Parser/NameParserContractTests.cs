using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

[Trait("Target", "Shared")]
public sealed class NameParserContractTests
{
    [Theory]
    [InlineData("A.B<C<int>>", SyntaxKind.QualifiedName)]
    [InlineData("Dictionary<(prefix: string?, name: string, arity: int, signature: string, valueType: string), (getter: object?, setter: object?)>", SyntaxKind.GenericName)]
    [InlineData("A<B<C<D<E<F<G<H<I<J<K<int>>>>>>>>>>>", SyntaxKind.GenericName)]
    [InlineData("F<(int, int, int, int, int, int, int, int) -> (left: int, right: int)>", SyntaxKind.GenericName)]
    [InlineData("int?", SyntaxKind.NullableType)]
    [InlineData("int[]", SyntaxKind.ArrayType)]
    [InlineData("int[10][,]", SyntaxKind.ArrayType)]
    [InlineData("A | B & C", SyntaxKind.UnionType)]
    [InlineData("A & B", SyntaxKind.IntersectionType)]
    [InlineData("()", SyntaxKind.UnitType)]
    [InlineData("(int, string)", SyntaxKind.TupleType)]
    [InlineData("(int)", SyntaxKind.ParenthesizedType)]
    [InlineData("(int, string) -> bool", SyntaxKind.FunctionType)]
    [InlineData("int -> string", SyntaxKind.FunctionType)]
    [InlineData("&int", SyntaxKind.ByRefType)]
    [InlineData("*int", SyntaxKind.PointerType)]
    public void TypeNamesPreserveShapeAndSource(string source, SyntaxKind kind)
    {
        var parser = Create(source);
        var result = parser.ParseTypeName();
        Assert.Equal(kind, result.Kind);
        Assert.Equal(source, result.CreateRed().ToFullString());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(SyntaxKind.EndOfFileToken, parser.PeekToken().Kind);
    }

    [Fact]
    public void NestedGenericClosersLeaveAssignmentTokenForCaller()
    {
        var parser = Create("A<B<C>>=value");
        var result = parser.ParseTypeName();
        Assert.Equal("A<B<C>>", result.CreateRed().ToFullString());
        Assert.Equal(SyntaxKind.EqualsToken, parser.ReadToken().Kind);
        Assert.Equal("value", parser.ReadToken().Text);
        Assert.Empty(parser.Diagnostics);
    }

    [Fact]
    public void OmittedTypeArgumentsPreserveSeparators()
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader("Dictionary<,>"))), true);
        var result = parser.ParseTypeName();
        Assert.Equal("Dictionary<,>", result.CreateRed().ToFullString());
        Assert.Empty(parser.Diagnostics);
    }

    [Fact]
    public void SingleElementTupleReportsDiagnosticAndKeepsSource()
    {
        var parser = Create("(int,)");
        var result = parser.ParseTypeName();
        Assert.Equal(SyntaxKind.TupleType, result.Kind);
        Assert.Equal("(int,)", result.CreateRed().ToFullString());
        Assert.Single(parser.Diagnostics);
    }

    [Theory]
    [InlineData("A<B<C<D<E<F<G<H<I<J<K<int")]
    [InlineData("A<B<C<D<E<F<G<H<I<J<K<int; next")]
    [InlineData("A<B<C<D<E<F<G<H<I<J<K<int && next > value")]
    public void UnterminatedOrExpressionLikeListsLeaveLessThanForCaller(string source)
    {
        var parser = Create(source);
        var result = parser.ParseUnqualifiedName();
        Assert.Equal(SyntaxKind.IdentifierName, result.Kind);
        Assert.Equal("A", result.CreateRed().ToFullString());
        Assert.Equal(SyntaxKind.LessThanToken, parser.PeekToken().Kind);
    }

    [Theory]
    [InlineData("(first: int, second: string) -> bool", 2)]
    [InlineData("(first /*label*/ : int) -> int", 1)]
    [InlineData("F<(first: int, second: string) -> bool>", 2)]
    [InlineData("(int, second: List<int>) -> bool", 1)]
    public void FunctionParameterNamesReportErrorsWithoutDroppingSource(string source, int count)
    {
        var parser = Create(source);
        var result = parser.ParseTypeName();
        Assert.Equal(source, result.CreateRed().ToFullString());
        Assert.Equal(count, parser.Diagnostics.Count(d => d.Descriptor == CompilerDiagnostics.UnexpectedTokenInIncompleteSyntax));
        Assert.All(parser.Diagnostics.Where(d => d.Descriptor == CompilerDiagnostics.UnexpectedTokenInIncompleteSyntax), diagnostic =>
        {
            var text = source.Substring(diagnostic.Span.Start, diagnostic.Span.Length);
            Assert.StartsWith((string)diagnostic.Args[0]!, text);
            Assert.EndsWith(":", text);
        });
        Assert.DoesNotContain(parser.Diagnostics, d => d.Descriptor == CompilerDiagnostics.SingleElementTupleTypeNotAllowed);
        Assert.Equal(SyntaxKind.EndOfFileToken, parser.PeekToken().Kind);
    }

    [Fact]
    public void TupleValuedFunctionParameterRetainsItsElementNames()
    {
        const string source = "((first: int, second: string)) -> bool";
        var parser = Create(source);
        var result = parser.ParseTypeName();
        Assert.Equal(source, result.CreateRed().ToFullString());
        Assert.Empty(parser.Diagnostics);
    }

    private static NameSyntaxParser Create(string source) => new(new BaseParseContext(new Lexer(new StringReader(source))));
}
