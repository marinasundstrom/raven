using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SequencePatternBindingTests
{
    [Theory]
    [InlineData(null, 5, 2)]
    [InlineData(SyntaxKind.None, 3, 0)]
    [InlineData(SyntaxKind.LetKeyword, 6, 3)]
    public void FixedSegmentsAndRestBindWithKnownLengths(SyntaxKind? keyword, int length, int restWidth)
    {
        var services = new Services(length);
        var diagnostics = new DiagnosticBag();
        var pattern = SequencePatternBinding.Bind(services, diagnostics, Parse("[..0x2, ..., _]"), services.Input, keyword);

        Assert.Empty(diagnostics.AsEnumerable());
        Assert.True(pattern.IsSequence);
        Assert.Equal(1, pattern.RestIndex);
        Assert.Equal(new[] { 2, -1, 1 }, pattern.ElementWidths.ToArray());
        Assert.Equal(new int?[] { 2, restWidth }, services.Slices);
        Assert.Same(services.Item, pattern.Elements[2].Type);
        Assert.Equal(keyword is null, pattern.Designator is not null);
        Assert.All(services.Keywords, k => Assert.Equal(keyword, k));
    }

    [Theory]
    [InlineData("[..2147483648]", 0)]
    [InlineData("[..2147483647, _]", 1)]
    [InlineData("[..2147483647, ..2]", 1)]
    public void WidthErrorIsLocalizedAndChildrenStillBind(string source, int index)
    {
        var services = new Services(2);
        var syntax = Parse(source);
        var diagnostics = new DiagnosticBag();
        var pattern = SequencePatternBinding.Bind(services, diagnostics, syntax, services.Input, SyntaxKind.LetKeyword);

        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal("RAV2001", diagnostic.Id);
        Assert.Equal(syntax.Elements[index].Span, diagnostic.Location.SourceSpan);
        Assert.Equal(syntax.Elements.Count, pattern.Elements.Length);
    }

    [Theory]
    [InlineData("[_, _]", 3)]
    [InlineData("[..3, ...]", 2)]
    public void ImpossibleDeconstructionLengthReportsMismatch(string source, int length)
    {
        var services = new Services(length);
        var diagnostics = new DiagnosticBag();
        SequencePatternBinding.Bind(services, diagnostics, Parse(source), services.Input, SyntaxKind.None);
        Assert.Equal("RAV0133", Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    private static SequencePatternSyntax Parse(string pattern)
        => SyntaxTree.ParseText($"let result = input is {pattern}").GetRoot().DescendantNodes()
            .OfType<SequencePatternSyntax>().Single();

    private sealed class Services : SequencePatternServices
    {
        public ArrayTypeSymbol Input { get; } = Make<ArrayTypeSymbol>(SymbolKind.Type, "Values", TypeKind.Array);
        public TypeSymbol Item { get; } = Named("A", "Example.Item");
        public TypeSymbol ErrorType => throw new InvalidOperationException();
        public List<int?> Slices { get; } = [];
        public List<SyntaxKind?> Keywords { get; } = [];

        public Services(int length)
        {
            Set(Input, "get_FixedLength", length);
            Set(Input, "get_IsNullable", false);
        }

        public TypeSymbol? GetElementType(TypeSymbol input) => Item;

        public TypeSymbol GetSliceType(TypeSymbol input, TypeSymbol element, int? length)
        {
            Assert.Same(Item, element);
            Slices.Add(length);
            return Input;
        }

        public BoundPattern BindElement(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword)
        {
            Keywords.Add(keyword);
            return new BoundDiscardPattern(type);
        }

        public BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
            => new BoundDiscardDesignator(type);

        public void ReportInvalidDeconstruction(TypeSymbol type, Location location)
            => throw new InvalidOperationException();
    }
}
