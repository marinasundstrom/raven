using System.Collections.Immutable;
using System.IO;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class LocalMacroCompilationTests
{
    private const string Source = "macro Answer() { expand 42 }";

    private static Compilation Consumer() => Compilation.Create("Test",
        [SyntaxTree.ParseText("func Main() { Answer!() }")],
        new CompilationOptions(OutputKind.ConsoleApplication, performanceInstrumentation: new PerformanceInstrumentation()));

    private static Diagnostic Error(SyntaxTree tree) =>
        Diagnostic.Create(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext,
            tree.GetLocation(new TextSpan(6, 1)), "Consumer");

    [Fact]
    public void UnusedMacrosCheckSignaturesWithoutEmitting()
    {
        var services = new Services();
        var empty = Compilation.Create("Test");
        Assert.Null(empty.InitializeLocalMacros(services));
        Assert.Equal(0, services.Checks);
        var tree = SyntaxTree.ParseText(Source);
        services.Errors = [Error(tree)];
        var declarations = empty.AddMacroSyntaxTrees(tree);
        Assert.Null(declarations.InitializeLocalMacros(services));
        Assert.Equal("RAV0103", Assert.Single(declarations.MacroPartitionDiagnostics).Id);
        Assert.Equal(1, services.Checks);
        Assert.Equal(0, services.Probes);
        Assert.Equal(0, services.Lowered);
        Assert.Equal(0, services.Emissions);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ReusesSuccessfulAndFailedEmissionWithoutRepeatingWork(bool success)
    {
        var services = new Services { Success = success };
        var seed = Consumer();
        var first = seed.AddMacroSyntaxTrees(SyntaxTree.ParseText(Source));
        var reference = first.InitializeLocalMacros(services);
        Assert.Equal(success, reference is not null);
        var tree = SyntaxTree.ParseText(Source);
        var next = seed.AddMacroSyntaxTrees(tree);
        next.TransferIncrementalStateFrom(first, new([], []));
        Assert.Same(reference, next.InitializeLocalMacros(services));
        if (success)
            Assert.Empty(next.MacroPartitionDiagnostics);
        else
            Assert.Same(tree, Assert.Single(next.MacroPartitionDiagnostics).Location.SourceTree);
        Assert.Equal(1, services.Checks);
        Assert.Equal(1, services.Lowered);
        Assert.Equal(1, services.Emissions);
        Assert.Equal(0, services.Probes);
        Assert.Equal(1, seed.Options.PerformanceInstrumentation.Macros.LocalPartitionCompilations);
        Assert.Equal(1, seed.Options.PerformanceInstrumentation.Macros.LocalPartitionReuses);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ConsumerDependencyOnlyAllowsEmissionAfterSuccessfulRecovery(bool sibling)
    {
        var tree = SyntaxTree.ParseText(Source + (sibling ? "\nmacro Other() { expand 1 }" : ""));
        var compilation = Consumer().AddMacroSyntaxTrees(tree);
        var services = new Services { Errors = [Error(tree)] };
        Assert.Equal(sibling, compilation.InitializeLocalMacros(services) is not null);
        Assert.Equal("RAVM003", Assert.Single(compilation.MacroPartitionDiagnostics).Id);
        Assert.Equal(1, services.Probes);
        Assert.Equal(sibling ? 2 : 1, services.Checks);
        Assert.Equal(sibling ? 1 : 0, services.Lowered);
        Assert.Equal(sibling ? 1 : 0, services.Emissions);
    }

    private sealed class Services : LocalMacroCompilationServices, MacroLoweringServices
    {
        internal ImmutableArray<Diagnostic> Errors { get; set; } = [];
        internal bool Success { get; init; } = true;
        internal int Checks, Probes, Lowered, Emissions;

        public ImmutableArray<Diagnostic> GetDiagnostics(Compilation compilation, SyntaxTree? tree)
        {
            Assert.Equal(OutputKind.DynamicallyLinkedLibrary, compilation.Options.OutputKind);
            Assert.Empty(compilation.MacroSyntaxTrees);
            if (tree is not null)
            {
                Assert.Equal("Test.MacroDependencyProbe", compilation.AssemblyName);
                Assert.Contains(tree, compilation.SyntaxTrees);
                Assert.Equal(2, compilation.SyntaxTrees.Length);
                Probes++;
                return [];
            }

            Assert.Equal("Test.MacroSignatures", compilation.AssemblyName);
            return ++Checks == 1 ? Errors : [];
        }

        public MacroLoweringServices GetModel(Compilation compilation, SyntaxTree tree)
        {
            Assert.Same(tree, Assert.Single(compilation.SyntaxTrees));
            Lowered++;
            return this;
        }

        public Symbol? GetDeclaredSymbol(SyntaxNode declaration) => null;

        public EmitResult Emit(Compilation compilation, Stream image)
        {
            Assert.Equal("Test.Macros", compilation.AssemblyName);
            Emissions++;
            // The reference is lazy. Only its identity is used in this test.
            image.WriteByte(1);
            return new EmitResult(Success, Success ? [] : [Error(Assert.Single(compilation.SyntaxTrees))]);
        }
    }
}
