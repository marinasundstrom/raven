using System;
using System.Collections.Immutable;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class LocalMacroLookupTests
{
    [Theory]
    [InlineData("Sample", true, 0, true)]
    [InlineData("short", true, 0, true)]
    [InlineData("short", false, 0, false)]
    [InlineData("Sample", false, 0, false)]
    [InlineData("sample", true, 0, false)]
    [InlineData("Sample", true, 1, false)]
    [InlineData("Example.Sample", false, 0, true)]
    [InlineData("Example::Sample", false, 0, true)]
    [InlineData("Example.short", true, 0, false)]
    public void LocalNamesRespectQualificationScopeAliasAndArity(string name, bool imported, int arity, bool expected)
    {
        var consumer = SyntaxTree.ParseText((imported ? "import Example.*\n" : "") + "class C {}");
        var context = consumer.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var compilation = Compilation.Create("Test", [consumer]).AddMacroSyntaxTrees(
            SyntaxTree.ParseText("[MacroAlias(\"short\")] macro Sample() {}"));
        var symbol = Macro("Sample");
        var services = new Services(symbol);
        var result = compilation.ResolveLocalMacroDeclarationSymbol(services, context, name, arity, out var ambiguous);
        Assert.False(ambiguous);
        Assert.Same(expected ? symbol : null, result);
    }

    [Theory]
    [InlineData(true, true, true)]
    [InlineData(true, false, false)]
    [InlineData(false, true, false)]
    public void SuffixRequiresAnAttachedMacroAndAttributeContext(bool attached, bool attribute, bool expected)
    {
        var consumer = SyntaxTree.ParseText("[SampleMacro] class C {}");
        var context = attribute ? (SyntaxNode)consumer.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single()
            : consumer.GetRoot();
        var compilation = Compilation.Create("Test", [consumer]).AddMacroSyntaxTrees(SyntaxTree.ParseText("macro Sample() {}"));
        var symbol = Macro("Sample", attached);
        var result = compilation.ResolveLocalMacroDeclarationSymbol(new Services(symbol), context,
            "Example::SampleMacro", 0, out var ambiguous);
        Assert.False(ambiguous);
        Assert.Same(expected ? symbol : null, result);
    }

    [Fact]
    public void AliasCollisionStopsAtSecondMatchAcrossFiles()
    {
        var consumer = SyntaxTree.ParseText("import Example.*\nclass C {}");
        var compilation = Compilation.Create("Test", [consumer]).AddMacroSyntaxTrees(
            SyntaxTree.ParseText("macro Unknown() {}\nmacro Sample() {}"),
            SyntaxTree.ParseText("[MacroAlias(\"Sample\")] macro Another() {}"),
            SyntaxTree.ParseText("macro Unvisited() {}"));
        var services = new Services(null, Macro("Sample"), Macro("Another"));
        var result = compilation.ResolveLocalMacroDeclarationSymbol(services, consumer.GetRoot(), "Sample", 0, out var ambiguous);
        Assert.True(ambiguous);
        Assert.Null(result);
        Assert.Equal(2, services.Models);
    }

    private static MacroDeclarationSymbol Macro(string name, bool attached = false)
    {
        var symbol = Make<MacroDeclarationSymbol>(SymbolKind.Macro, name);
        Set(symbol, "get_CanonicalName", "Example." + name);
        Set(symbol, "get_Arity", 0);
        Set(symbol, "get_ApplicationKind", attached ? MacroApplicationKind.Attached : MacroApplicationKind.Freestanding);
        return symbol;
    }

    private sealed class Services(params MacroDeclarationSymbol?[] symbols) : LocalMacroCompilationServices, MacroLoweringServices
    {
        private int _index;
        internal int Models { get; private set; }

        public MacroLoweringServices GetModel(Compilation compilation, SyntaxTree tree)
        {
            Assert.Same(compilation.MacroSyntaxTrees[Models++], tree);
            return this;
        }

        public Symbol? GetDeclaredSymbol(SyntaxNode declaration) => symbols[_index++];
        public ImmutableArray<Diagnostic> GetDiagnostics(Compilation compilation, SyntaxTree? tree) => throw new NotSupportedException();
        public EmitResult Emit(Compilation compilation, Stream image) => throw new NotSupportedException();
    }
}
