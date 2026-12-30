using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroProjectionContractTests
{
    [Theory]
    [InlineData("valid")]
    [InlineData("missing")]
    [InlineData("language")]
    [InlineData("span")]
    [InlineData("length")]
    [InlineData("failure")]
    [InlineData("unrequested-cancellation")]
    public void ProjectionValidatesProviderOutputAndIsolatesFailures(string mode)
    {
        var services = new Services("let value = M! { abc }");
        var invocation = Invocation(services.SyntaxTree);
        MacroEmbeddedLanguageProjection? supplied = null;
        services.Provider.Project = context =>
        {
            if (mode == "failure") throw new InvalidOperationException();
            if (mode == "unrequested-cancellation") throw new OperationCanceledException();
            if (mode == "missing") return null;
            return supplied = new(mode == "language" ? " " : "html",
                mode == "length" ? "" : context.GetBodyText(),
                mode == "span" ? new TextSpan(0, context.BodySpan.Length) : context.BodySpan);
        };
        var result = MacroEmbeddedLanguageProjectionService.GetProjection(services, invocation, invocation, default);
        if (mode == "valid") Assert.Same(supplied, result);
        else Assert.Null(result);
        Assert.Same(invocation, services.LastResolutionContext);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    public void UnavailableProjectionReturnsNull(int mode)
    {
        var services = new Services(mode == 1 ? "let value = M!()" : "let value = M! { abc }")
        {
            Found = mode != 2,
            HasTokenBody = mode != 3,
            UseProvider = mode != 4
        };
        var invocation = mode == 0 ? SyntaxFactory.ParseExpression("1") : (SyntaxNode)Invocation(services.SyntaxTree);
        Assert.Null(MacroEmbeddedLanguageProjectionService.GetProjection(services, invocation, invocation, default));
        Assert.Equal(0, services.ContextCalls);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CancellationPropagatesBeforeAndAfterProvider(bool duringProvider)
    {
        using var cancellation = new CancellationTokenSource();
        var services = new Services("let value = M! { abc }");
        var invocation = Invocation(services.SyntaxTree);
        services.Provider.Project = context =>
        {
            cancellation.Cancel();
            return context.CreateEmbeddedLanguageProjection("html", context.GetBodyText());
        };
        if (!duringProvider) cancellation.Cancel();
        Assert.Throws<OperationCanceledException>(() => MacroEmbeddedLanguageProjectionService.GetProjection(
            services, invocation, invocation, cancellation.Token));
        Assert.Equal(duringProvider ? 1 : 0, services.ContextCalls);
    }

    [Theory]
    [InlineData("start", true)]
    [InlineData("middle", true)]
    [InlineData("end", true)]
    [InlineData("outside", false)]
    public void PositionLookupUsesCachedRegionsAndInclusiveBodyBoundary(string location, bool expected)
    {
        var services = new Services("let value = M! { abc }");
        var invocation = Invocation(services.SyntaxTree);
        var body = services.CreateFragmentContext(invocation, default).BodySpan;
        var position = location switch { "start" => body.Start, "middle" => body.Start + 2, "end" => body.End, _ => 1 };
        Assert.Equal(expected, MacroEmbeddedLanguageProjectionService.TryFindInvocationAtPosition(
            services, position, default, out var found, out var resolution));
        if (expected)
        {
            Assert.NotNull(found);
            Assert.Equal(invocation.Span, found.Span);
            Assert.Same(found, resolution);
            Assert.Equal(1, services.CachedRegionCalls);
        }
        else Assert.Null(found);
        Assert.Equal(0, services.Provider.ProjectionCalls);
    }

    [Theory]
    [InlineData("Block")]
    [InlineData("Expression")]
    [InlineData("Statement")]
    public void NestedLookupKeepsAuthoredResolutionContext(string kindName)
    {
        var services = new Services("let value = outer! { M! { abc } }");
        services.RegionKind = Enum.Parse<MacroFragmentKind>(kindName);
        var position = services.Source.IndexOf("abc", StringComparison.Ordinal) + 1;
        Assert.True(MacroEmbeddedLanguageProjectionService.TryFindInvocationAtPosition(
            services, position, default, out var found, out var resolution));
        Assert.NotNull(found);
        Assert.NotNull(resolution);
        Assert.Contains("outer!", resolution.ToString());
        Assert.StartsWith("M!", found.ToString());
        Assert.Same(resolution, services.LastResolutionContext);
        var projection = MacroEmbeddedLanguageProjectionService.GetProjection(services, found, resolution, default);
        Assert.NotNull(projection);
        Assert.Equal(" abc ", projection.Text);
        Assert.Equal(projection.Text, services.Source.Substring(projection.Span.Start, projection.Span.Length));
        Assert.Equal(1, services.CachedRegionCalls);
    }

    [Theory]
    [InlineData(15, true)]
    [InlineData(16, false)]
    public void NestedLookupHonorsDepthLimit(int outerCount, bool expected)
    {
        var source = "let value = " + string.Concat(Enumerable.Repeat("outer! { ", outerCount)) +
            "M! { abc }" + string.Concat(Enumerable.Repeat(" }", outerCount));
        var services = new Services(source);
        Assert.Equal(expected, MacroEmbeddedLanguageProjectionService.TryFindInvocationAtPosition(
            services, source.IndexOf("abc", StringComparison.Ordinal) + 1, default, out var found, out _));
        Assert.Equal(expected, found is not null);
        Assert.Equal(1, services.CachedRegionCalls);
    }

    [Fact]
    public void FragmentWithoutNestedInvocationDoesNotFallBackToOuterProjection()
    {
        var services = new Services("let value = outer! { 1 + 2 }");
        Assert.False(MacroEmbeddedLanguageProjectionService.TryFindInvocationAtPosition(
            services, services.Source.IndexOf('2'), default, out var found, out _));
        Assert.Null(found);
    }

    private static FreestandingMacroExpressionSyntax Invocation(SyntaxTree tree)
        => tree.GetRoot().DescendantNodes().OfType<FreestandingMacroExpressionSyntax>().Single();

    private sealed class Provider : IMacroDefinition, IMacroExecutor, IMacroEmbeddedLanguageProvider, IMacroFragmentProvider
    {
        public Func<TokenTreeMacroContext, MacroEmbeddedLanguageProjection?> Project = context =>
            context.CreateEmbeddedLanguageProjection("html", context.GetBodyText());
        public Func<TokenTreeMacroContext, ImmutableArray<MacroFragmentRegion>> Regions = _ => [];
        public ImmutableArray<MacroFragmentRegion> GetFragmentRegions(TokenTreeMacroContext context) => Regions(context);
        public int ProjectionCalls;
        public MacroApplicationKind ApplicationKind => MacroApplicationKind.Freestanding;
        public MacroExecutionResult Expand(MacroExecutionContext context) => throw new InvalidOperationException("Projection must not execute expansion");
        public MacroEmbeddedLanguageProjection? GetEmbeddedLanguageProjection(TokenTreeMacroContext context)
        {
            ProjectionCalls++;
            return Project(context);
        }
    }

    private sealed class PlainMacro : IMacroDefinition, IMacroExecutor
    {
        public MacroApplicationKind ApplicationKind => MacroApplicationKind.Freestanding;
        public MacroExecutionResult Expand(MacroExecutionContext context) => throw new InvalidOperationException("Projection must not execute expansion");
    }

    private sealed class Services(string source) : MacroProjectionServices
    {
        public string Source { get; } = source;
        public SyntaxTree SyntaxTree { get; } = SyntaxTree.ParseText(source);
        public Provider Provider { get; } = new();
        public bool Found = true, HasTokenBody = true, UseProvider = true;
        public int ContextCalls, CachedRegionCalls;
        public SyntaxNode? LastResolutionContext;
        public MacroFragmentKind RegionKind = MacroFragmentKind.Block;
        public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        {
            LastResolutionContext = context;
            Provider.Regions = tokenContext => name == "outer"
                ? [tokenContext.CreateFragmentRegion(RegionKind, new TextSpan(0, tokenContext.BodySpan.Length))]
                : [];
            IMacroExecutor definition = UseProvider ? Provider : new PlainMacro();
            var descriptor = new MacroDefinitionDescriptor(definition, MacroApplicationKind.Freestanding, MacroInvocationTargets.Expression,
                null, HasTokenBody ? MacroCarrierKinds.TokenTree : MacroCarrierKinds.Parenthesized,
                HasTokenBody ? MacroBodyRequirement.Required : MacroBodyRequirement.None, MacroTarget.None, [], false, false);
            macro = new("test", descriptor, definition, name, []);
            isAmbiguous = false;
            return Found;
        }
        public TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken)
        {
            ContextCalls++;
            return new(new SyntaxServices(), invocation, null, [], cancellationToken);
        }
        public TokenTreeMacroContext CreateFragmentContext(SyntaxNode syntax, CancellationToken cancellationToken)
        {
            Assert.True(FreestandingMacroInvocation.TryCreate(syntax, out var invocation));
            return new(new SyntaxServices(), invocation, null, [], cancellationToken);
        }
        public ImmutableArray<MacroFragmentRegion> GetInputFragmentRegions(SyntaxNode syntax, CancellationToken cancellationToken)
        {
            CachedRegionCalls++;
            if (!Source.Contains("outer!", StringComparison.Ordinal)) return [];
            var context = CreateFragmentContext(syntax, cancellationToken);
            return [context.CreateFragmentRegion(RegionKind, new TextSpan(0, context.BodySpan.Length))];
        }
        public FreestandingMacroExpansionResult? GetFreestandingMacroExpansion(SyntaxNode syntax, CancellationToken cancellationToken)
            => throw new InvalidOperationException("Projection must not execute expansion");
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
