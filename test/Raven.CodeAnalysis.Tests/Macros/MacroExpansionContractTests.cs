using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroExpansionContractTests
{
    [Fact]
    public void ReplacementMapPairsRepeatedSyntaxAcrossRootsInSourceOrder()
    {
        var tree = SyntaxTree.ParseText("");
        var model = Compilation.Create("Test", [tree]).GetSemanticModel(tree);
        var value = SyntaxFactory.IdentifierName("value");
        var statement = SyntaxFactory.ExpressionStatement(value);
        var original = SyntaxFactory.Block(SyntaxFactory.List<StatementSyntax>([statement, statement, statement]));
        var first = SyntaxFactory.ExpressionStatement(value);
        var second = SyntaxFactory.ExpressionStatement(value);

        model.RegisterMacroReplacementSyntaxTrees(original, [first, second]);

        Assert.True(model.TryGetMacroReplacementSyntax(original, out var root));
        Assert.Same(first, root);
        var uses = original.DescendantNodes().OfType<IdentifierNameSyntax>().ToArray();
        Assert.Equal(3, uses.Length);
        Assert.True(model.TryGetMacroReplacementSyntax(uses[0], out var firstUse));
        Assert.Same(first, firstUse.Parent);
        Assert.True(model.TryGetMacroReplacementSyntax(uses[1], out var secondUse));
        Assert.Same(second, secondUse.Parent);
        Assert.False(model.TryGetMacroReplacementSyntax(uses[2], out _));
    }

    [Fact]
    public void ReplacementMapKeepsDifferentTreesWithSharedSyntaxSeparate()
    {
        var root = SyntaxTree.ParseText("class C {}").GetRoot();
        var tree = SyntaxTree.Create(root, filePath: "a.rvn");
        var other = SyntaxTree.Create(root, filePath: "b.rvn");
        var model = Compilation.Create("Test", [tree]).GetSemanticModel(tree);
        var original = Assert.IsType<ClassDeclarationSyntax>(tree.GetRoot().Members[0]);
        var unrelated = Assert.IsType<ClassDeclarationSyntax>(other.GetRoot().Members[0]);
        var replacement = Assert.IsType<ClassDeclarationSyntax>(SyntaxFactory.ParseMemberDeclaration("class D {}"));

        model.RegisterMacroReplacementSyntax(original, replacement);
        model.RegisterMacroContainingTypeSyntax(original, replacement);

        Assert.True(model.TryGetMacroReplacementSyntax(tree.GetRoot().Members[0], out var mapped));
        Assert.Same(replacement, mapped);
        Assert.False(model.TryGetMacroReplacementSyntax(unrelated, out _));
        Assert.False(model.TryGetMacroContainingTypeSyntax(unrelated, out _));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExpressionExpansionRetainsContextAndControlsRegistration(bool register)
    {
        var invocation = Expression("let value = M<int>!()");
        var executor = new Executor(_ => MacroExecutionResult.Freestanding(
            FreestandingMacroExpansionResult.FromExpression(SyntaxFactory.ParseExpression("42"))));
        var services = new Services(executor);
        var diagnostics = new DiagnosticBag();
        var result = MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics, registerGeneratedSyntax: register);
        Assert.NotNull(result);
        Assert.Equal("42", result!.Node!.ToString());
        Assert.Same(invocation.Parent, result.Node.Parent);
        Assert.Equal(typeof(int), result.ExpressionResultType);
        Assert.Equal(register ? 1 : 0, services.Trees.Count);
        Assert.Equal(1, services.FreestandingCalls);
        Assert.Equal("M<int>", Assert.Single(services.TypeArgumentNames).ToString());
        Assert.IsType<FreestandingMacroContext>(Assert.Single(executor.Contexts).Context);
        Assert.Empty(diagnostics.AsEnumerable());
    }

    [Fact]
    public void TokenBodyUsesTokenContextAndStatementCategory()
    {
        var invocation = Expression("func Run() { M! { body }; }");
        Assert.NotNull(invocation.TokenTree);
        var statement = Assert.IsType<ExpressionStatementSyntax>(invocation.Parent);
        Assert.Equal(invocation.Span, statement.Expression.Span);
        var services = new Services(new Executor(_ => MacroExecutionResult.Freestanding(new FreestandingMacroExpansionResult
        {
            Node = SyntaxFactory.ParseStatement("return")
        })));
        var diagnostics = new DiagnosticBag();
        var result = MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics);
        Assert.Empty(diagnostics.AsEnumerable());
        Assert.IsAssignableFrom<StatementSyntax>(result!.Node);
        var context = Assert.IsType<TokenTreeMacroContext>(Assert.Single(services.Executor.Contexts).Context);
        Assert.Contains("body", context.GetBodyText());
        Assert.Empty(diagnostics.AsEnumerable());
    }

    [Fact]
    public void NamespaceMemberExpansionAcceptsTraversalViews()
    {
        var invocation = Expression("M!()\nlet sentinel = 1");
        var generated = SyntaxFactory.ParseMemberDeclaration("class Generated {}")!;
        var services = new Services(new Executor(_ => MacroExecutionResult.Freestanding(
            FreestandingMacroExpansionResult.FromMembers(ImmutableArray.Create(generated)))));
        var diagnostics = new DiagnosticBag();
        var result = MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics);
        Assert.Empty(diagnostics.AsEnumerable());
        Assert.True(result!.HasMemberExpansion);
        Assert.IsType<ClassDeclarationSyntax>(Assert.Single(result.Members));
        Assert.IsType<CompilationUnitSyntax>(result.Members[0].Parent);
    }

    [Fact]
    public void WrongCategoryDropsExpansionButRetainsMetadata()
    {
        var invocation = Expression("let value = M!()");
        var note = MacroExpansionDiagnostic.Warning("provider note", code: "NOTE");
        var services = new Services(new Executor(_ => MacroExecutionResult.Freestanding(new FreestandingMacroExpansionResult
        {
            Node = SyntaxFactory.ParseStatement("return"),
            MacroDiagnostics = [note]
        })));
        var diagnostics = new DiagnosticBag();
        var result = MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics);
        Assert.Null(result!.Node);
        Assert.Same(note, Assert.Single(result.MacroDiagnostics));
        Assert.Contains(diagnostics.AsEnumerable(), d => d.Id == "RAVM022" && d.Location.SourceSpan == invocation.Name.Span);
        Assert.Contains(diagnostics.AsEnumerable(), d => d.Id == "RAVM021" && d.GetMessage().Contains("NOTE: provider note"));
        Assert.Empty(services.Trees);
    }

    [Fact]
    public void ReportedDiagnosticsDoNotMutateSharedEmptyResult()
    {
        var invocation = Expression("let value = M!()");
        var services = new Services(new Executor(context =>
        {
            context.Context.ReportDiagnostic(MacroExpansionDiagnostic.Warning("reported"));
            return MacroExecutionResult.Freestanding(FreestandingMacroExpansionResult.Empty);
        }));
        var diagnostics = new DiagnosticBag();
        var result = MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics);
        Assert.NotSame(FreestandingMacroExpansionResult.Empty, result);
        Assert.Single(result!.MacroDiagnostics);
        Assert.Empty(FreestandingMacroExpansionResult.Empty.MacroDiagnostics);
        Assert.Equal("RAVM021", Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ProviderFailuresUnwrapAndReportAtInvocation(bool wrap)
    {
        var invocation = Expression("let value = M!()");
        var failure = new InvalidOperationException("provider failed");
        var services = new Services(new Executor(_ => throw (wrap ? new TargetInvocationException(failure) : failure)));
        var diagnostics = new DiagnosticBag();
        Assert.Null(MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics));
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal("RAVM020", diagnostic.Id);
        Assert.Contains("provider failed", diagnostic.GetMessage());
        Assert.Equal(invocation.Name.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void CancellationBeforeExpansionDoesNotInvokeProviderOrInstrumentation()
    {
        using var cancellation = new CancellationTokenSource();
        cancellation.Cancel();
        var services = new Services(new Executor(_ => throw new Exception("must not execute")));
        Assert.Throws<OperationCanceledException>(() => MacroExpansionService.ExpandFreestandingMacro(
            services, Expression("let value = M!()"), new DiagnosticBag(), cancellation.Token));
        Assert.Equal(0, services.FreestandingCalls);
        Assert.Empty(services.Executor.Contexts);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void WrappedCancellationPreservesFailureIdentityWhenCanceled(bool canceled)
    {
        using var cancellation = new CancellationTokenSource();
        if (canceled) cancellation.Cancel();
        var failure = new OperationCanceledException(cancellation.Token);
        var services = new Services(new Executor(_ => throw new TargetInvocationException(failure)));
        var diagnostics = new DiagnosticBag();
        var invocation = Expression("let value = M!()");
        if (canceled)
            Assert.Same(failure, Assert.Throws<OperationCanceledException>(() => MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics)));
        else
        {
            Assert.Null(MacroExpansionService.ExpandFreestandingMacro(services, invocation, diagnostics));
            Assert.Equal("RAVM020", Assert.Single(diagnostics.AsEnumerable()).Id);
        }
    }

    [Fact]
    public void AttachedExpansionChainsReplacementAndRetainsOriginalTarget()
    {
        var target = SyntaxTree.ParseText("#[M] #[M] class Original {}").GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var replacement = SyntaxTree.ParseText("class Replaced {}").GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var services = new Services(new Executor(_ => MacroExecutionResult.Attached(new MacroExpansionResult
        {
            ReplacementDeclaration = replacement
        }), MacroApplicationKind.Attached));
        var diagnostics = new DiagnosticBag();
        var results = MacroExpansionService.ExpandAttachedMacros(services, target, diagnostics);
        Assert.Equal(2, results.Count);
        Assert.Equal(2, services.AttachedCalls);
        Assert.Equal(2, services.Trees.Count);
        var contexts = services.Executor.Contexts.Select(c => Assert.IsType<AttachedMacroContext>(c.Context)).ToArray();
        Assert.Same(target, contexts[0].CurrentDeclaration);
        Assert.Same(replacement, contexts[1].CurrentDeclaration);
        Assert.All(contexts, c => Assert.Same(target, c.TargetDeclaration));
        Assert.Empty(diagnostics.AsEnumerable());
    }

    [Fact]
    public void AttachedMemberExpansionPreservesSiblingOrderingAndContext()
    {
        var root = SyntaxTree.ParseText("class Container { #[M] func Existing() {} func Tail() {} }").GetRoot();
        var target = root.DescendantNodes().OfType<MethodDeclarationSyntax>().First();
        var services = new Services(new Executor(_ => MacroExecutionResult.Attached(new MacroExpansionResult
        {
            ReplacementDeclaration = Method("Replacement"),
            IntroducedMembers = [Method("Before")],
            PeerDeclarations = [Method("After")]
        }), MacroApplicationKind.Attached));
        var diagnostics = new DiagnosticBag();
        var result = Assert.Single(MacroExpansionService.ExpandAttachedMacros(services, target, diagnostics)).Value!;
        Assert.Empty(diagnostics.AsEnumerable());
        var parent = Assert.IsType<ClassDeclarationSyntax>(result.ReplacementDeclaration!.Parent);
        Assert.Equal("Container", parent.Identifier.ValueText);
        Assert.Equal(new[] { "Before", "Replacement", "After", "Tail" }, parent.Members.OfType<MethodDeclarationSyntax>().Select(m => m.Identifier.ValueText));
        Assert.Equal("Before", Assert.IsType<MethodDeclarationSyntax>(Assert.Single(result.IntroducedMembers)).Identifier.ValueText);
        Assert.Equal("After", Assert.IsType<MethodDeclarationSyntax>(Assert.Single(result.PeerDeclarations)).Identifier.ValueText);
        Assert.Equal(3, services.Trees.Count);
    }

    [Fact]
    public void UnresolvedInvocationDoesNotConstructOrExecuteContext()
    {
        var services = new Services(new Executor(_ => throw new Exception("must not execute"))) { ImportedFound = false };
        var diagnostics = new DiagnosticBag();
        Assert.Null(MacroExpansionService.ExpandFreestandingMacro(services, Expression("let value = M!()"), diagnostics));
        Assert.Equal("RAVM010", Assert.Single(diagnostics.AsEnumerable()).Id);
        Assert.Empty(services.Executor.Contexts);
        Assert.Empty(services.TypeArgumentNames);
        Assert.Equal(1, services.FreestandingCalls);
    }

    private static MethodDeclarationSyntax Method(string name)
        => SyntaxTree.ParseText($"class Temporary {{ func {name}() {{}} }}")
            .GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();

    private static FreestandingMacroExpressionSyntax Expression(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<FreestandingMacroExpressionSyntax>().Single();
    }

    private sealed class Executor(Func<MacroExecutionContext, MacroExecutionResult> expand,
        MacroApplicationKind application = MacroApplicationKind.Freestanding) : IMacroExecutor
    {
        public string Name => "M";
        public MacroApplicationKind ApplicationKind => application;
        public ImmutableArray<string> TypeParameters => [];
        public ImmutableArray<MacroExecutorParameter> Parameters => [];
        public List<MacroExecutionContext> Contexts { get; } = [];
        public MacroExecutionResult Expand(MacroExecutionContext context)
        {
            Contexts.Add(context);
            return expand(context);
        }
    }

    private sealed class Services(Executor executor) : MacroExpansionServices
    {
        private readonly SyntaxServices _syntax = new();
        public Executor Executor => executor;
        public bool ImportedFound = true;
        public int AttachedCalls;
        public int FreestandingCalls;
        public List<SyntaxTree> Trees { get; } = [];
        public List<TypeSyntax> TypeArgumentNames { get; } = [];
        private MacroDefinitionDescriptor Descriptor => new(executor, executor.ApplicationKind, MacroInvocationTargets.AllSingleNode,
            typeof(int), MacroCarrierKinds.Parenthesized | MacroCarrierKinds.TokenTree, MacroBodyRequirement.Optional,
            MacroTarget.Type | MacroTarget.Method, [], false, false);
        public void RecordAttachedExpansionInvocation() => AttachedCalls++;
        public void RecordFreestandingExpansionInvocation() => FreestandingCalls++;
        public AttachedMacroContext CreateAttachedContext(DeclarationAttachmentSyntax attribute, SyntaxNode target, SyntaxNode current, CancellationToken cancellationToken)
            => new(_syntax, attribute, target, current, cancellationToken);
        public TokenTreeMacroContext CreateTokenTreeContext(FreestandingMacroInvocation invocation, IMacroDefinition macro, CancellationToken cancellationToken)
            => new(_syntax, invocation, null, [], cancellationToken);
        public FreestandingMacroContext CreateFreestandingContext(FreestandingMacroInvocation invocation, CancellationToken cancellationToken)
            => new(_syntax, invocation, cancellationToken);
        public ImmutableArray<TypeSymbol> ResolveMacroTypeArguments(TypeSyntax name)
        {
            TypeArgumentNames.Add(name);
            return [];
        }
        public void RegisterGeneratedSyntaxTree(SyntaxTree tree) => Trees.Add(tree);
        public bool TryResolveAttachedMacro(SyntaxNode context, string name, out LoadedAttachedMacro macro, out bool isAmbiguous)
        {
            macro = new("test", Descriptor, executor, name, []);
            isAmbiguous = false;
            return ImportedFound;
        }
        public bool TryResolveFreestandingMacro(SyntaxNode context, string name, out LoadedFreestandingMacro macro, out bool isAmbiguous)
        {
            macro = new("test", Descriptor, executor, name, []);
            isAmbiguous = false;
            return ImportedFound;
        }
        public bool TryResolveLocalMacro(SyntaxNode context, string name, int arity, out MacroKind kind, out bool isAmbiguous)
        {
            kind = default;
            isAmbiguous = false;
            return false;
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
