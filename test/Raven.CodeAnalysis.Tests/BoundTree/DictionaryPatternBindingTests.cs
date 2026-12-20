using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class DictionaryPatternBindingTests
{
    [Theory]
    [InlineData(null)]
    [InlineData(SyntaxKind.None)]
    [InlineData(SyntaxKind.LetKeyword)]
    public void KeysAndValuesBindInSourceOrderAndEveryRepeatedKeyHasItsOwnLocation(SyntaxKind? keyword)
    {
        var services = new Services();
        var diagnostics = new DiagnosticBag();
        var syntax = Parse("[1: _, 1: _, 1: _]");
        var result = DictionaryPatternBinding.Bind(services, diagnostics, syntax, services.Input, keyword);
        Assert.Same(services.Input, result.InputType);
        Assert.Same(services.Receiver, result.ReceiverType);
        Assert.Same(services.Key, result.KeyType);
        Assert.Same(services.Value, result.ValueType);
        Assert.Equal(3, result.Entries.Length);
        Assert.Equal(new[] { "key", "value", "key", "value", "key", "value" }, services.Events);
        Assert.All(services.Keywords, k => Assert.Equal(keyword, k));
        Assert.Equal(keyword is null, result.Designator is not null);
        var errors = diagnostics.AsEnumerable().OrderBy(d => d.Location.SourceSpan.Start).ToArray();
        Assert.Equal(2, errors.Length);
        Assert.All(errors, d => Assert.Equal("RAV1615", d.Id));
        Assert.Equal(syntax.Entries[1].Key.Span, errors[0].Location.SourceSpan);
        Assert.Equal(syntax.Entries[2].Key.Span, errors[1].Location.SourceSpan);
    }

    [Theory]
    [InlineData(null)]
    [InlineData(SyntaxKind.None)]
    public void MissingReceiverStillBindsChildrenWithErrorTypes(SyntaxKind? keyword)
    {
        var services = new Services { Missing = true };
        var diagnostics = new DiagnosticBag();
        var syntax = Parse("[1: _]");
        var result = DictionaryPatternBinding.Bind(services, diagnostics, syntax, services.Input, keyword);
        Assert.Equal(BoundExpressionReason.TypeMismatch, result.Reason);
        Assert.Same(services.ErrorType, result.ReceiverType);
        Assert.Same(services.ErrorType, result.KeyType);
        Assert.Same(services.ErrorType, result.ValueType);
        Assert.Single(result.Entries);
        Assert.Equal(keyword is not null, services.InvalidDeconstruction);
        Assert.Equal(keyword is not null, diagnostics.IsEmpty);
    }

    [Theory]
    [InlineData("numeric", true)]
    [InlineData("boxing", true)]
    [InlineData("user", false)]
    public void OnlyBuiltInConstantConversionsParticipateInDuplicateDetection(string kind, bool duplicate)
    {
        var services = new Services();
        Set(services.Key, "get_SpecialType", SpecialType.System_Int64);
        var conversion = kind switch
        {
            "numeric" => new Conversion(isImplicit: true, isNumeric: true),
            "boxing" => new Conversion(isImplicit: true, isBoxing: true),
            _ => new Conversion(isImplicit: true, isUserDefined: true)
        };
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, services.Value);
        services.Keys.Enqueue(new BoundConversionExpression(literal, services.Key, conversion));
        services.Keys.Enqueue(kind == "numeric"
            ? new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1L, services.Key)
            : new BoundConversionExpression(literal, services.Key, conversion));
        var diagnostics = new DiagnosticBag();
        DictionaryPatternBinding.Bind(services, diagnostics, Parse("[1: _, 1: _]"), services.Input, null);
        Assert.Equal(duplicate, diagnostics.AsEnumerable().Any(d => d.Id == "RAV1615"));
    }

    private static DictionaryPatternSyntax Parse(string pattern)
        => SyntaxTree.ParseText($"let result = input is {pattern}").GetRoot().DescendantNodes()
            .OfType<DictionaryPatternSyntax>().Single();

    private sealed class Services : DictionaryPatternServices
    {
        public NamedTypeSymbol Input { get; } = Named("A", "Example.Input");
        public NamedTypeSymbol Receiver { get; } = Named("A", "Example.Map");
        public TypeSymbol ErrorType { get; } = Named("A", "Example.Error");
        public TypeSymbol Key { get; } = Named("A", "Example.Key");
        public TypeSymbol Value { get; } = Named("A", "Example.Value");
        public Queue<BoundExpression> Keys { get; } = new();
        public List<string> Events { get; } = [];
        public List<SyntaxKind?> Keywords { get; } = [];
        public bool Missing { get; init; }
        public bool InvalidDeconstruction { get; private set; }

        public Services()
        {
            Set(Input, "get_IsNullable", false);
            Set(Input, "get_Arity", 0);
            Set(Input, "get_IsUnion", false);
            Set(Input, "get_IsUnionCase", false);
            Set(Input, "get_IsTupleType", false);
            Set(Input, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
            Set(Receiver, "get_TypeArguments", ImmutableArray.Create(Key, Value));
        }

        public NamedTypeSymbol? ResolveReceiver(TypeSymbol type, bool matching) => Missing ? null : Receiver;

        public BoundExpression BindKey(ExpressionSyntax syntax, TypeSymbol keyType)
        {
            Assert.Same(Missing ? ErrorType : Key, keyType);
            Events.Add("key");
            return Keys.TryDequeue(out var key) ? key :
                new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, keyType);
        }

        public bool IsChecked(BoundExpression expression) => true;

        public BoundPattern BindValue(PatternSyntax syntax, TypeSymbol type, SyntaxKind? keyword)
        {
            Assert.Same(Missing ? ErrorType : Value, type);
            Events.Add("value");
            Keywords.Add(keyword);
            return new BoundDiscardPattern(type);
        }

        public BoundDesignator? BindDesignation(VariableDesignationSyntax? syntax, TypeSymbol type)
            => new BoundDiscardDesignator(type);

        public void ReportInvalidDeconstruction(TypeSymbol type, Location location)
            => InvalidDeconstruction = true;
    }
}
