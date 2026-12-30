using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class AnalyzerRegistrationTests
{
    [Fact]
    public void RegistrationPreservesCallbacksAndNormalizesKinds()
    {
        var fixture = new Fixture();
        var context = fixture.Context;
        context.EnableConcurrentExecution();
        context.ConfigureGeneratedCodeAnalysis(GeneratedCodeAnalysisFlags.ReportDiagnostics);
        var calls = new List<string>();
        context.RegisterCompilationAction(_ => calls.Add("compilation"));
        context.RegisterSyntaxTreeAction(_ => calls.Add("tree"));
        context.RegisterSymbolAction(_ => calls.Add("symbol"), SymbolKind.Method, SymbolKind.Type, SymbolKind.Method);
        context.RegisterSyntaxNodeAction(_ => calls.Add("document"), SyntaxKind.MethodDeclaration);
        context.RegisterSyntaxNodeAction(_ => calls.Add("node"), SyntaxNodeAnalysisScope.Node,
            SyntaxKind.MethodDeclaration, SyntaxKind.CompilationUnit, SyntaxKind.MethodDeclaration);
        context.RegisterOperationAction(_ => calls.Add("operation"), OperationKind.Invocation, OperationKind.Block, OperationKind.Invocation);

        Assert.True(fixture.Concurrent);
        Assert.Equal(GeneratedCodeAnalysisFlags.ReportDiagnostics, fixture.Mode);
        Assert.Empty(calls);
        Assert.Single(fixture.Compilations)(default);
        Assert.Single(fixture.Trees)(default);
        var symbol = Assert.Single(fixture.Symbols);
        Assert.Equal(new[] { SymbolKind.Type, SymbolKind.Method }, symbol.Kinds);
        symbol.Action(default);
        Assert.Equal(SyntaxNodeAnalysisScope.Document, fixture.Nodes[0].Scope);
        Assert.Equal(SyntaxNodeAnalysisScope.Node, fixture.Nodes[1].Scope);
        Assert.Equal(new[] { SyntaxKind.MethodDeclaration, SyntaxKind.CompilationUnit }.Order(), fixture.Nodes[1].Kinds);
        foreach (var registration in fixture.Nodes)
            registration.Action(default);
        var operation = Assert.Single(fixture.Operations);
        Assert.Equal(new[] { OperationKind.Block, OperationKind.Invocation }, operation.Kinds);
        operation.Action(default);
        Assert.Equal(new[] { "compilation", "tree", "symbol", "document", "node", "operation" }, calls);
    }

    [Fact]
    public void SingleKindRegistrationsSnapshotCallerArrays()
    {
        var fixture = new Fixture();
        var context = fixture.Context;
        var symbols = new[] { SymbolKind.Method };
        var syntax = new[] { SyntaxKind.MethodDeclaration };
        var operations = new[] { OperationKind.Invocation };
        context.RegisterSymbolAction(_ => { }, symbols);
        context.RegisterSyntaxNodeAction(_ => { }, syntax);
        context.RegisterOperationAction(_ => { }, operations);
        symbols[0] = SymbolKind.Field;
        syntax[0] = SyntaxKind.CompilationUnit;
        operations[0] = OperationKind.Block;

        Assert.Equal(SymbolKind.Method, Assert.Single(Assert.Single(fixture.Symbols).Kinds));
        Assert.Equal(SyntaxKind.MethodDeclaration, Assert.Single(Assert.Single(fixture.Nodes).Kinds));
        Assert.Equal(OperationKind.Invocation, Assert.Single(Assert.Single(fixture.Operations).Kinds));
    }

    [Fact]
    public void InvalidRegistrationsLeaveNoCallbacks()
    {
        var fixture = new Fixture();
        var context = fixture.Context;
        Assert.Throws<ArgumentNullException>("action", () => context.RegisterCompilationAction(null!));
        Assert.Throws<ArgumentNullException>("action", () => context.RegisterSyntaxTreeAction(null!));
        Assert.Throws<ArgumentNullException>("action", () => context.RegisterSymbolAction(null!));
        Assert.Throws<ArgumentNullException>("action", () => context.RegisterSyntaxNodeAction(null!));
        Assert.Throws<ArgumentNullException>("action", () => context.RegisterOperationAction(null!));
        Assert.Throws<ArgumentException>("symbolKinds", () => context.RegisterSymbolAction(_ => { }));
        Assert.Throws<ArgumentException>("syntaxKinds", () => context.RegisterSyntaxNodeAction(_ => { }, null!));
        Assert.Throws<ArgumentException>("operationKinds", () => context.RegisterOperationAction(_ => { }));
        Assert.Throws<ArgumentOutOfRangeException>("scope", () =>
            context.RegisterSyntaxNodeAction(_ => { }, (SyntaxNodeAnalysisScope)99, SyntaxKind.CompilationUnit));
        Assert.Empty(fixture.Compilations);
        Assert.Empty(fixture.Trees);
        Assert.Empty(fixture.Symbols);
        Assert.Empty(fixture.Nodes);
        Assert.Empty(fixture.Operations);
    }

    [Fact]
    public void AnalysisContextsForwardTheSameDiagnosticAndCancellationToken()
    {
        var tree = SyntaxTree.ParseText("class Example {}");
        var compilation = Compilation.Create("Callbacks", [tree], [],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var operation = new SimpleOperationImplementation(model, OperationKind.None, root, null, false);
        var diagnostic = Diagnostic.Create(DiagnosticDescriptor.Create(
            "TEST001", "Title", null, "", "Message", "Tests", DiagnosticSeverity.Warning), Location.None);
        var reported = new List<Diagnostic>();
        var token = new CancellationToken(canceled: true);
        var project = new CompilationAnalysisContext(compilation, null, reported.Add, token);
        var symbol = new SymbolAnalysisContext(compilation.Assembly, compilation, reported.Add, token);
        var document = new SyntaxTreeAnalysisContext(tree, compilation, reported.Add, token);
        var node = new SyntaxNodeAnalysisContext(root, model, compilation, reported.Add, token);
        var expression = new OperationAnalysisContext(operation, model, compilation, reported.Add, token);

        Assert.Null(project.SyntaxTree);
        Assert.Same(compilation.Assembly, symbol.Symbol);
        Assert.Same(tree, document.SyntaxTree);
        Assert.Same(root, node.Node);
        Assert.Same(model, node.SemanticModel);
        Assert.Same(tree, expression.SyntaxTree);
        Assert.Same(operation, expression.Operation);
        Assert.All(new[] { project.CancellationToken, symbol.CancellationToken, document.CancellationToken,
            node.CancellationToken, expression.CancellationToken }, actual => Assert.Equal(token, actual));
        project.ReportDiagnostic(diagnostic);
        symbol.ReportDiagnostic(diagnostic);
        document.ReportDiagnostic(diagnostic);
        node.ReportDiagnostic(diagnostic);
        expression.ReportDiagnostic(diagnostic);
        Assert.Equal(5, reported.Count);
        Assert.All(reported, item => Assert.Same(diagnostic, item));
    }

    private sealed class Fixture
    {
        internal readonly List<Action<CompilationAnalysisContext>> Compilations = [];
        internal readonly List<Action<SyntaxTreeAnalysisContext>> Trees = [];
        internal readonly List<SymbolActionRegistration> Symbols = [];
        internal readonly List<SyntaxNodeActionRegistration> Nodes = [];
        internal readonly List<OperationActionRegistration> Operations = [];
        internal bool Concurrent;
        internal GeneratedCodeAnalysisFlags Mode;
        internal AnalysisContext Context => new(Compilations, Trees, Symbols, Nodes, Operations,
            () => Concurrent = true, mode => Mode = mode);
    }
}
