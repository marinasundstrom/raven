using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroFragmentRegionContractTests
{
    [Fact]
    public void DirectProviderWinsAndRegionsAreFilteredAndSorted()
    {
        var first = Region(2, 1);
        var second = Region(2, 3);
        var last = Region(5, 1);
        var services = new Services(new Provider(_ => [last, second, null!, first]));
        var invocation = Invocation();
        var result = MacroFragmentRegionService.GetFragmentRegions(services, invocation, invocation.Parent!, default);
        Assert.Equal(new[] { first, second, last }, result);
        Assert.Same(invocation.Parent, services.ResolutionContext);
        Assert.Equal("M", services.Name);
        Assert.Equal(1, services.ContextCalls);
        Assert.Equal(0, services.ExpansionCalls);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MetadataFallbackUsesExpansion(bool missing)
    {
        var region = Region(1, 2);
        var services = new Services(new MetadataProvider())
        {
            Expansion = missing ? null : new FreestandingMacroExpansionResult { FragmentRegions = [region] }
        };
        var invocation = Invocation();
        var result = MacroFragmentRegionService.GetFragmentRegions(services, invocation, invocation, default);
        Assert.Equal(missing ? 0 : 1, result.Length);
        if (!missing) Assert.Same(region, result[0]);
        Assert.Equal(1, services.ExpansionCalls);
        Assert.Same(invocation, services.ExpansionSyntax);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    public void UnavailableInvocationDoesNotCreateContext(int mode)
    {
        var services = new Services(new Provider(_ => throw new InvalidOperationException()))
        {
            Found = mode != 2,
            HasTokenBody = mode != 3
        };
        SyntaxNode syntax = mode == 0 ? SyntaxFactory.ParseExpression("1") : Invocation(mode == 1 ? "M!()" : "M! { body }");
        Assert.Empty(MacroFragmentRegionService.GetFragmentRegions(services, syntax, syntax, default));
        Assert.Equal(0, services.ContextCalls);
    }

    [Fact]
    public void MissingCapabilityAndDefaultRegionsReturnInitializedEmpty()
    {
        foreach (var macro in new Executor[] { new Executor(), new Provider(_ => default) })
        {
            var invocation = Invocation();
            var result = MacroFragmentRegionService.GetFragmentRegions(new Services(macro), invocation, invocation, default);
            Assert.False(result.IsDefault);
            Assert.Empty(result);
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ProviderFailureIsIsolatedIncludingUnrequestedCancellation(bool cancellation)
    {
        var services = new Services(new Provider(_ => throw (cancellation ? new OperationCanceledException() : new InvalidOperationException())));
        var invocation = Invocation();
        Assert.Empty(MacroFragmentRegionService.GetFragmentRegions(services, invocation, invocation, default));
    }

    [Fact]
    public void CancellationBeforeResolutionDoesNotCallHost()
    {
        using var source = new CancellationTokenSource();
        source.Cancel();
        var services = new Services(new Executor());
        var invocation = Invocation();
        Assert.Throws<OperationCanceledException>(() => MacroFragmentRegionService.GetFragmentRegions(services, invocation, invocation, source.Token));
        Assert.Null(services.ResolutionContext);
    }

    [Fact]
    public void CancellationAfterProviderResultPropagates()
    {
        using var source = new CancellationTokenSource();
        var services = new Services(new Provider(context =>
        {
            Assert.Equal(source.Token, context.CancellationToken);
            source.Cancel();
            return [];
        }));
        var invocation = Invocation();
        Assert.Throws<OperationCanceledException>(() => MacroFragmentRegionService.GetFragmentRegions(services, invocation, invocation, source.Token));
    }

    private static MacroFragmentRegion Region(int start, int length)
        => new(MacroFragmentKind.Expression, new TextSpan(start, length), new TextSpan(20 + start, length), [], null);

    private static FreestandingMacroExpressionSyntax Invocation(string text = "M! { body }")
    {
        var tree = SyntaxTree.ParseText("let value = " + text);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<FreestandingMacroExpressionSyntax>().Single();
    }

    private class Executor : IMacroExecutor
    {
        public MacroApplicationKind ApplicationKind => MacroApplicationKind.Freestanding;
        public MacroExecutionResult Expand(MacroExecutionContext context) => throw new InvalidOperationException("Unexpected execution");
    }

    private sealed class MetadataProvider : Executor, IMacroExpansionMetadataProvider;

    private sealed class Provider(Func<TokenTreeMacroContext, ImmutableArray<MacroFragmentRegion>> regions)
        : Executor, IMacroFragmentProvider, IMacroExpansionMetadataProvider
    {
        public ImmutableArray<MacroFragmentRegion> GetFragmentRegions(TokenTreeMacroContext context) => regions(context);
    }

    private sealed class Services(Executor executor) : MacroToolingServices
    {
        public bool Found = true;
        public bool HasTokenBody = true;
        public int ContextCalls;
        public int ExpansionCalls;
        public SyntaxNode? ResolutionContext;
        public SyntaxNode? ExpansionSyntax;
        public string? Name;
        public FreestandingMacroExpansionResult? Expansion;

        public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        {
            ResolutionContext = context;
            Name = name;
            var descriptor = new MacroDefinitionDescriptor(executor, MacroApplicationKind.Freestanding, MacroInvocationTargets.Expression,
                null, HasTokenBody ? MacroCarrierKinds.TokenTree : MacroCarrierKinds.Parenthesized,
                HasTokenBody ? MacroBodyRequirement.Required : MacroBodyRequirement.None, MacroTarget.None, [], false, false);
            macro = new("test", descriptor, executor, name, []);
            isAmbiguous = false;
            return Found;
        }

        public TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken)
        {
            ContextCalls++;
            Assert.Same(executor, macro);
            return new(new SyntaxServices(), invocation, null, [], cancellationToken);
        }

        public FreestandingMacroExpansionResult? GetFreestandingMacroExpansion(SyntaxNode syntax, CancellationToken cancellationToken)
        {
            ExpansionCalls++;
            ExpansionSyntax = syntax;
            return Expansion;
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
