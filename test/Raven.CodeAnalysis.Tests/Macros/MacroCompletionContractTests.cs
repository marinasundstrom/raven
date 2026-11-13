using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroCompletionContractTests
{
    [Fact]
    public void MapsCoordinatesPreservesMetadataFiltersDeduplicatesAndSorts()
    {
        var symbol = Named("A", "Example.Item");
        Set(symbol, "Equals", (Func<object?[]?, object?>)(arguments => ReferenceEquals(symbol, arguments![0])));
        var provider = new Provider((context, position) =>
        {
            Assert.Equal(2, position);
            var duplicate = new MacroCompletionItem("alpha", "insert", new TextSpan(1, 2), 1, "documentation", symbol);
            return [new("beta", "beta", new TextSpan(0, 0)), duplicate, duplicate with { },
                new("Alpha", "upper", new TextSpan(0, 1)), null!,
                new("outside", "bad", new TextSpan(context.BodySpan.Length, 1))];
        });
        var services = new Services(provider);
        var invocation = Invocation();
        var start = invocation.TokenTree!.OpenBraceToken.Span.End;
        Assert.True(MacroCompletionService.TryGetCompletions(services, invocation, invocation.Parent!, start + 2, default, out var items));
        Assert.Equal(new[] { "Alpha", "alpha", "beta" }, items.Select(item => item.DisplayText));
        var mapped = items[1];
        Assert.Equal(new TextSpan(start + 1, 2), mapped.ReplacementSpan);
        Assert.Equal("insert", mapped.InsertionText);
        Assert.Equal(1, mapped.CursorOffset);
        Assert.Equal("documentation", mapped.Description);
        Assert.Same(symbol, mapped.Symbol);
        Assert.Same(invocation.Parent, services.ResolutionContext);
        Assert.Equal("M", services.Name);
        Assert.Equal(0, services.ExpansionCalls);
    }

    [Theory]
    [InlineData(-1, false)]
    [InlineData(0, true)]
    [InlineData(1, true)]
    [InlineData(2, false)]
    public void BodyBoundariesAreInclusive(int boundary, bool handled)
    {
        var invocation = Invocation();
        var start = invocation.TokenTree!.OpenBraceToken.Span.End;
        var end = invocation.TokenTree.CloseBraceToken.SpanStart;
        var position = boundary switch { -1 => start - 1, 0 => start, 1 => end, _ => end + 1 };
        var calls = 0;
        var services = new Services(new Provider((context, relative) =>
        {
            calls++;
            Assert.Equal(position - start, relative);
            return [];
        }));
        Assert.Equal(handled, MacroCompletionService.TryGetCompletions(services, invocation, invocation, position, default, out var items));
        Assert.Equal(handled ? 1 : 0, calls);
        Assert.False(items.IsDefault);
        Assert.Empty(items);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    public void UnavailableInvocationDoesNotClaimCompletions(int mode)
    {
        Executor executor = mode == 4 ? new Executor() : new Provider((_, _) => throw new InvalidOperationException());
        var services = new Services(executor) { Found = mode != 2, HasTokenBody = mode != 3 };
        SyntaxNode syntax = mode == 0 ? SyntaxFactory.ParseExpression("1") : Invocation(mode == 1 ? "M!()" : "M! { body }");
        Assert.False(MacroCompletionService.TryGetCompletions(services, syntax, syntax, syntax.Span.Start, default, out var items));
        Assert.Empty(items);
        Assert.Equal(0, services.ContextCalls);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    public void EmptyOrFailingProviderStillOwnsPosition(int mode)
    {
        var services = new Services(new Provider((_, _) => mode switch
        {
            0 => default,
            1 => throw new InvalidOperationException("provider failure"),
            _ => throw new OperationCanceledException("not requested")
        }));
        var invocation = Invocation();
        Assert.True(MacroCompletionService.TryGetCompletions(services, invocation, invocation,
            invocation.TokenTree!.OpenBraceToken.Span.End, default, out var items));
        Assert.False(items.IsDefault);
        Assert.Empty(items);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RequestedCancellationPropagates(bool before)
    {
        using var source = new CancellationTokenSource();
        var provider = new Provider((context, _) =>
        {
            Assert.Equal(source.Token, context.CancellationToken);
            source.Cancel();
            return [];
        });
        var services = new Services(provider);
        var invocation = Invocation();
        if (before) source.Cancel();
        Assert.Throws<OperationCanceledException>(() => MacroCompletionService.TryGetCompletions(services, invocation, invocation,
            invocation.TokenTree!.OpenBraceToken.Span.End, source.Token, out _));
        Assert.Equal(before ? 0 : 1, services.ContextCalls);
    }

    [Fact]
    public void CompletionRecordPreservesCopyEqualityInitAndInheritance()
    {
        var item = new CompletionItem("display", "insert", new TextSpan(1, 2));
        Assert.Null(item.CursorOffset);
        Assert.Null(item.Description);
        Assert.Null(item.Symbol);
        var equal = new CompletionItem("display", "insert", new TextSpan(1, 2));
        Assert.Equal(item, equal);
        Assert.Equal(item.GetHashCode(), equal.GetHashCode());
        Assert.True(item == equal);
        Assert.NotEqual(item, item with { Description = "changed" });
        Assert.False(typeof(CompletionItem).IsSealed);
        var derived = new DerivedCompletion("display", new TextSpan(1, 2), 7);
        CompletionItem changed = derived with { Description = "docs" };
        Assert.Equal(7, Assert.IsType<DerivedCompletion>(changed).Extra);
        Assert.Null(derived.Description);
        Assert.Contains(typeof(System.Runtime.CompilerServices.IsExternalInit),
            typeof(CompletionItem).GetProperty("Description")!.SetMethod!.ReturnParameter.GetRequiredCustomModifiers());
    }

    private sealed record DerivedCompletion(string Display, TextSpan Span, int Extra) : CompletionItem(Display, Display, Span);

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

    private sealed class Provider(Func<TokenTreeMacroContext, int, ImmutableArray<MacroCompletionItem>> provide)
        : Executor, IMacroCompletionProvider
    {
        public ImmutableArray<MacroCompletionItem> GetCompletions(TokenTreeMacroContext context, int bodyRelativePosition) => provide(context, bodyRelativePosition);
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
            throw new InvalidOperationException("Completion must not expand the macro");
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
