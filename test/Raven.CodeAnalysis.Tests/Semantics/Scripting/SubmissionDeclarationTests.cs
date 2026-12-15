using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using FileScope = Raven.CodeAnalysis.FileScopeInfo;
using Model = Raven.CodeAnalysis.SemanticModel;
using Services = Raven.CodeAnalysis.SubmissionDeclarationServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SubmissionDeclarationTests
{
    [Theory]
    [InlineData("let x = 1", false)]
    [InlineData("namespace Example\nfunc Main() -> int => 0", true)]
    [InlineData("namespace A { func One() {} namespace B { func Two() {} } }", false)]
    [InlineData("func Outer() { func Main() {} }\nclass C { func Method() {} }", false)]
    public void FileScopeIndexesOnlyFileAndNamespaceFunctionsInOrder(string source, bool main)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        var root = tree.GetRoot();
        var scope = FileScope.Collect(root);
        var expected = root.DescendantNodes().OfType<GlobalStatementSyntax>()
            .Where(Compilation.IsTopLevelFunctionMember).Select(global => global.Span);

        Assert.Equal(expected, scope.Functions.Select(global => global.Span));
        Assert.Equal(main, scope.HasMain);
        Assert.DoesNotContain(scope.Globals, global => global.Statement is FunctionStatementSyntax);
    }

    [Fact]
    public void OrdinaryCompilationSkipsSubmissionBinding()
    {
        var tree = SyntaxTree.ParseText("let value = 1");
        var model = new Model(Compilation.Create("Program", [tree]), tree);
        var host = new Host(tree.GetRoot());
        Assert.Empty(model.GetSubmissionDeclarations(host));
        Assert.Empty(host.Events);
    }

    [Theory]
    [InlineData(SourceCodeKind.Script)]
    [InlineData(SourceCodeKind.Interactive)]
    public void SubmissionBindsBeforeProjectingLocalsAndFunctions(SourceCodeKind kind)
    {
        var tree = SyntaxTree.ParseText("""
            func Read() { func Nested() {} }
            let value = 1
            let missing = 2
            Read()
            func Write() {}
            """, new ParseOptions { Kind = kind });
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        var model = new Model(Compilation.CreateScriptCompilation("Script", tree), tree);
        var host = new Host(tree.GetRoot());

        var declarations = model.GetSubmissionDeclarations(host);

        Assert.Equal(new[] { "ready", "source", "functions", "program", "value", "missing", "Read", "Write" }, host.Events);
        Assert.Equal(new[] { "value", "Read", "Write" }, declarations.Select(symbol => symbol.Name));
    }

    private sealed class Host(CompilationUnitSyntax root) : Services
    {
        private readonly FileScope _scope = FileScope.Collect(root);
        public List<string> Events { get; } = [];

        public void EnsureBindingReady() => Events.Add("ready");
        public void EnsureSourceDeclarationsComplete() => Events.Add("source");
        public void DeclareFunctions(CompilationUnitSyntax unit) => Events.Add("functions");
        public void BindProgram(CompilationUnitSyntax unit) => Events.Add("program");
        public IReadOnlyList<GlobalStatementSyntax> GetBindableGlobals(CompilationUnitSyntax unit) => _scope.Globals;
        public FileScope GetFileScope(CompilationUnitSyntax unit) => _scope;

        public Symbol? GetDeclaredSymbol(SyntaxNode node)
        {
            if (node is VariableDeclaratorSyntax variable)
            {
                var name = variable.Identifier.ValueText;
                Events.Add(name);
                return name == "missing" ? null : Make<LocalSymbol>(SymbolKind.Local, name);
            }

            var function = Assert.IsType<FunctionStatementSyntax>(node);
            Events.Add(function.Identifier.ValueText);
            return Make<MethodSymbol>(SymbolKind.Method, function.Identifier.ValueText);
        }
    }
}
