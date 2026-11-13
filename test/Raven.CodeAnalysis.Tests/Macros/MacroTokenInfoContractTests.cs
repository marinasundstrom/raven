using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroTokenInfoContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void OptionalFailuresAndInvalidValuesFallBackToCompilerKeywords(bool fail)
    {
        var provider = new Provider
        {
            Kind = _ => fail ? throw new InvalidOperationException() : " ",
            Classify = (_, _) => fail ? throw new InvalidOperationException() : (MacroTokenClassification)9999,
            Symbol = (_, _) => throw new InvalidOperationException()
        };
        var services = new Services(provider);
        var invocation = Invocation("from item");
        var tokens = MacroTokenInfoService.GetTokens(services, invocation, invocation, default);
        Assert.Equal(new[] { "from", "item" }, tokens.Select(token => token.Text));
        Assert.Equal(MacroTokenClassification.Keyword, tokens[0].Classification);
        Assert.Equal(MacroTokenClassification.Default, tokens[1].Classification);
        Assert.Null(tokens[0].KindName);
        Assert.Equal(nameof(SyntaxKind.IdentifierToken), tokens[1].KindName);
        Assert.All(tokens, token =>
        {
            Assert.Null(token.Symbol);
            Assert.Equal(BodyStart(invocation) + token.BodyRelativeSpan.Start, token.Span.Start);
        });
    }

    [Fact]
    public void ContributedMetadataIsFilteredSortedAndDoesNotInvokeFallbackProviders()
    {
        var invocation = Invocation("abcdef");
        var first = Token(invocation, 1, 1);
        var second = Token(invocation, 1, 2);
        var last = Token(invocation, 4, 1);
        var provider = new MetadataProvider { Kind = _ => throw new InvalidOperationException("Unexpected fallback") };
        var services = new Services(provider)
        {
            Expansion = new FreestandingMacroExpansionResult
            {
                TokenInfos = [last, second, null!, first,
                new(SyntaxFactory.Identifier("bad"), new TextSpan(0, 1), new TextSpan(0, 1), "invalid", MacroTokenClassification.Default, null),
                Token(invocation, 100, 1)]
            }
        };
        var result = MacroTokenInfoService.GetTokens(services, invocation, invocation, default);
        Assert.Equal(new[] { first, second, last }, result);
        Assert.Equal(0, provider.KindCalls);
        Assert.Equal(0, services.CachedRegionCalls);
        Assert.Same(invocation, services.ExpansionSyntax);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MissingContributionFallsBackToTokenStream(bool missing)
    {
        var services = new Services(new MetadataProvider())
        {
            Expansion = missing ? null : FreestandingMacroExpansionResult.Empty
        };
        var invocation = Invocation("item");
        Assert.Equal("item", Assert.Single(MacroTokenInfoService.GetTokens(services, invocation, invocation, default)).Text);
        Assert.Equal(1, services.CachedRegionCalls);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DeclaredFragmentLocalsUseAuthoredSpansAndRespectProviderPrecedence(bool alternateContext, bool explicitSymbol)
    {
        var invocation = Invocation("item");
        var type = Named("A", "Example.Local");
        var local = new MacroFragmentLocal("item", type, new TextSpan(1, 4), new TextSpan(BodyStart(invocation) + 1, 4));
        var provider = new Provider { Symbol = (_, _) => explicitSymbol ? type : null };
        var services = new Services(provider) { LocalSymbol = type };
        services.Regions = [new(MacroFragmentKind.Expression, new TextSpan(0, 6), new TextSpan(BodyStart(invocation), 6), [local], null)];
        provider.Regions = _ => services.Regions;
        var context = alternateContext ? invocation.Parent! : invocation;
        var token = Assert.Single(MacroTokenInfoService.GetTokens(services, invocation, context, default));
        Assert.Same(type, token.Symbol);
        Assert.Equal(alternateContext ? 0 : 1, services.CachedRegionCalls);
        Assert.Equal(alternateContext ? 2 : 1, services.ResolveCalls);
        Assert.Equal(explicitSymbol ? 0 : 1, services.LocalCalls);
        if (!explicitSymbol)
        {
            Assert.Same(local, services.LastLocal);
            Assert.Equal(local.DeclarationSpan, services.LastLocalSpan);
            Assert.Same(invocation, services.LocalSyntax);
        }
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    public void UnavailableInvocationReturnsInitializedEmpty(int mode)
    {
        var services = new Services(new Provider()) { Found = mode != 2, HasTokenBody = mode != 3 };
        SyntaxNode syntax = mode == 0 ? SyntaxFactory.ParseExpression("1") : mode == 1
            ? SyntaxTree.ParseText("let value = M!()").GetRoot().DescendantNodes().OfType<FreestandingMacroExpressionSyntax>().Single()
            : Invocation("item");
        var result = MacroTokenInfoService.GetTokens(services, syntax, syntax, default);
        Assert.False(result.IsDefault);
        Assert.Empty(result);
        Assert.Equal(0, services.ContextCalls);
    }

    [Theory]
    [InlineData("before")]
    [InlineData("metadata")]
    [InlineData("last-kind")]
    [InlineData("last-symbol")]
    [InlineData("empty-regions")]
    public void RequestedCancellationCannotReturnSuccessfulSnapshot(string stage)
    {
        using var source = new CancellationTokenSource();
        var invocation = Invocation(stage == "empty-regions" ? "" : "item");
        Provider provider = stage == "metadata" ? new MetadataProvider() : new Provider();
        var services = new Services(provider);
        if (stage == "before") source.Cancel();
        if (stage == "metadata")
        {
            services.OnExpansion = source.Cancel;
            services.Expansion = new FreestandingMacroExpansionResult { TokenInfos = [Token(invocation, 1, 4)] };
        }
        if (stage == "last-kind") provider.Kind = _ => { source.Cancel(); throw new OperationCanceledException(source.Token); };
        if (stage == "last-symbol") provider.Symbol = (_, _) => { source.Cancel(); return null; };
        if (stage == "empty-regions") services.OnRegions = source.Cancel;
        Assert.Throws<OperationCanceledException>(() => MacroTokenInfoService.GetTokens(services, invocation, invocation, source.Token));
    }

    private static int BodyStart(FreestandingMacroExpressionSyntax invocation) => invocation.TokenTree!.OpenBraceToken.Span.End;

    private static MacroTokenInfo Token(FreestandingMacroExpressionSyntax invocation, int start, int length)
        => new(SyntaxFactory.Identifier("item"), new TextSpan(start, length), new TextSpan(BodyStart(invocation) + start, length), "provided", MacroTokenClassification.Identifier, null);

    private static FreestandingMacroExpressionSyntax Invocation(string body)
    {
        var tree = SyntaxTree.ParseText("let value = M! { " + body + " }");
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<FreestandingMacroExpressionSyntax>().Single();
    }

    private class Provider : IMacroExecutor, IMacroTokenKindProvider, IMacroTokenClassifier, IMacroTokenSymbolProvider, IMacroFragmentProvider
    {
        public Func<int, string?> Kind = _ => null;
        public Func<TokenTreeMacroContext, SyntaxToken, MacroTokenClassification> Classify = (_, _) => MacroTokenClassification.Default;
        public Func<TokenTreeMacroContext, SyntaxToken, Symbol?> Symbol = (_, _) => null;
        public Func<TokenTreeMacroContext, ImmutableArray<MacroFragmentRegion>> Regions = _ => [];
        public int KindCalls;
        public MacroApplicationKind ApplicationKind => MacroApplicationKind.Freestanding;
        public MacroExecutionResult Expand(MacroExecutionContext context) => throw new InvalidOperationException("Unexpected execution");
        public string? GetTokenKindName(int rawKind) { KindCalls++; return Kind(rawKind); }
        public MacroTokenClassification ClassifyToken(TokenTreeMacroContext context, SyntaxToken token) => Classify(context, token);
        public Symbol? GetTokenSymbol(TokenTreeMacroContext context, SyntaxToken token) => Symbol(context, token);
        public ImmutableArray<MacroFragmentRegion> GetFragmentRegions(TokenTreeMacroContext context) => Regions(context);
    }

    private sealed class MetadataProvider : Provider, IMacroExpansionMetadataProvider;

    private sealed class Services(Provider provider) : MacroTokenInfoServices
    {
        public bool Found = true;
        public bool HasTokenBody = true;
        public int ResolveCalls, ContextCalls, CachedRegionCalls, LocalCalls;
        public FreestandingMacroExpansionResult? Expansion;
        public ImmutableArray<MacroFragmentRegion> Regions = [];
        public Symbol? LocalSymbol;
        public MacroFragmentLocal? LastLocal;
        public TextSpan LastLocalSpan;
        public SyntaxNode? ExpansionSyntax, LocalSyntax;
        public Action? OnExpansion, OnRegions;
        public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        {
            ResolveCalls++;
            var descriptor = new MacroDefinitionDescriptor(provider, MacroApplicationKind.Freestanding, MacroInvocationTargets.Expression,
                null, HasTokenBody ? MacroCarrierKinds.TokenTree : MacroCarrierKinds.Parenthesized,
                HasTokenBody ? MacroBodyRequirement.Required : MacroBodyRequirement.None, MacroTarget.None, [], false, false);
            macro = new("test", descriptor, provider, name, []);
            isAmbiguous = false;
            return Found;
        }
        public TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken)
        {
            ContextCalls++;
            return new(new SyntaxServices(), invocation, null, [new MacroKeyword("from", 90001)], cancellationToken);
        }
        public FreestandingMacroExpansionResult? GetFreestandingMacroExpansion(SyntaxNode syntax, CancellationToken cancellationToken)
        {
            ExpansionSyntax = syntax;
            OnExpansion?.Invoke();
            return Expansion;
        }
        public ImmutableArray<MacroFragmentRegion> GetFragmentRegions(SyntaxNode syntax, CancellationToken cancellationToken)
        {
            CachedRegionCalls++;
            OnRegions?.Invoke();
            return Regions;
        }
        public Symbol CreateFragmentLocalSymbol(SyntaxNode syntax, MacroFragmentLocal local, TextSpan span)
        {
            LocalCalls++;
            LocalSyntax = syntax;
            LastLocal = local;
            LastLocalSpan = span;
            return LocalSymbol ?? throw new InvalidOperationException("Unexpected local construction");
        }
    }

    private sealed class SyntaxServices : MacroFragmentServices, MacroArgumentServices
    {
        public MacroArgumentServices ArgumentServices => this;
        public TypeSymbol ErrorType => throw new InvalidOperationException("Unexpected semantic query");
        public TypeSymbol CharacterType => throw new InvalidOperationException("Unexpected semantic query");
        public NamedTypeSymbol? GetSequenceDefinition(bool asynchronous) => throw new InvalidOperationException("Unexpected semantic query");
        public TypeSymbol? GetExpressionType(SyntaxNode invocation, ExpressionSyntax expression) => throw new InvalidOperationException("Unexpected semantic query");
        public TypeInfo GetTypeInfo(SyntaxNode invocation, ExpressionSyntax expression) => throw new InvalidOperationException("Unexpected semantic query");
        public SymbolInfo GetSymbolInfo(SyntaxNode invocation, ExpressionSyntax expression) => throw new InvalidOperationException("Unexpected semantic query");
        public TypeSymbol GetSpecialType(SpecialType specialType) => throw new InvalidOperationException("Unexpected semantic query");
        public TypeSymbol? GetArgumentType(ExpressionSyntax expression) => throw new InvalidOperationException("Unexpected semantic query");
        public TypeSymbol? ResolveConstraint(Type runtimeType) => throw new InvalidOperationException("Unexpected semantic query");
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination) => throw new InvalidOperationException("Unexpected semantic query");
    }
}
