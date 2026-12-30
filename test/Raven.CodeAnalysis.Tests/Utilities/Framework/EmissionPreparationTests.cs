using System;
using System.Collections.Immutable;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class EmissionPreparationTests
{
    private const string Marker = "[assembly: RavenCompilerPlugin]\n";

    private static Diagnostic Message(string id, DiagnosticSeverity severity) =>
        Diagnostic.Create(DiagnosticDescriptor.Create(id, id, "", "", id, "test", severity, true), Location.None);

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OrdinaryCompilationPreservesIdentityAndMergesSuppliedDiagnostics(bool supplied)
    {
        var original = Compilation.Create("Test").AddMacroSyntaxTrees(SyntaxTree.ParseText("macro Local() {}"));
        var first = Message("TEST001", DiagnosticSeverity.Warning);
        var second = Message("TEST002", DiagnosticSeverity.Warning);
        var services = new Services([second]);
        var prepared = original.PrepareForEmission(services, supplied ? [first, second] : null, out var diagnostics);
        Assert.Same(original, prepared);
        Assert.Equal(supplied ? new[] { first, second } : [second], diagnostics.ToArray());
        Assert.Equal(1, services.Checks);
        Assert.Empty(services.Models);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AnySourceErrorStopsBeforePluginLowering(bool suppliedError)
    {
        var original = Compilation.Create("Test").AddMacroSyntaxTrees(SyntaxTree.ParseText(Marker + "macro M() {}"));
        var error = Message("TEST003", DiagnosticSeverity.Error);
        var services = new Services(suppliedError ? [] : [error]);
        Assert.Null(original.PrepareForEmission(services, suppliedError ? [error] : [], out var diagnostics));
        Assert.Same(error, Assert.Single(diagnostics));
        Assert.Equal(1, services.Checks);
        Assert.Empty(services.Models);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void PluginChecksLoweredTreesInSourceOrderBeforeEmission(bool consumerMarker, bool pluginError)
    {
        var consumer = SyntaxTree.ParseText((consumerMarker ? Marker : "") + "class Helper {}");
        var first = SyntaxTree.ParseText((consumerMarker ? "" : Marker) + "macro First() {}");
        var second = SyntaxTree.ParseText("macro Second() {}");
        var original = Compilation.Create("Test", [consumer]).AddMacroSyntaxTrees(first, second);
        var source = Message("TEST004", DiagnosticSeverity.Warning);
        var plugin = Message("TEST005", pluginError ? DiagnosticSeverity.Error : DiagnosticSeverity.Warning);
        var services = new Services([source], [plugin]);
        var prepared = original.PrepareForEmission(services, null, out var diagnostics);
        Assert.Equal(new[] { source, plugin }, diagnostics.ToArray());
        Assert.Equal(2, services.Checks);
        Assert.Equal(new[] { first, second }, services.Models);
        var checkedPlugin = Assert.IsType<Compilation>(services.Plugin);
        if (pluginError)
            Assert.Null(prepared);
        else
            Assert.Same(checkedPlugin, prepared);
        Assert.Equal(original.AssemblyName, checkedPlugin.AssemblyName);
        Assert.Equal(OutputKind.DynamicallyLinkedLibrary, checkedPlugin.Options.OutputKind);
        Assert.Equal(original.Options.TargetPlatform, checkedPlugin.Options.TargetPlatform);
        Assert.Empty(checkedPlugin.MacroSyntaxTrees);
        Assert.Equal(3, checkedPlugin.SyntaxTrees.Length);
        Assert.Same(consumer, checkedPlugin.SyntaxTrees[0]);
        Assert.Contains("class FirstMacro", checkedPlugin.SyntaxTrees[1].GetRoot().ToFullString());
        Assert.Contains("class SecondMacro", checkedPlugin.SyntaxTrees[2].GetRoot().ToFullString());
        Assert.Equal(new[] { first, second }, original.MacroSyntaxTrees);
    }

    private sealed class Services(ImmutableArray<Diagnostic> source, ImmutableArray<Diagnostic> plugin = default)
        : LocalMacroCompilationServices, MacroLoweringServices
    {
        internal int Checks { get; private set; }
        internal Compilation? Plugin { get; private set; }
        internal System.Collections.Generic.List<SyntaxTree> Models { get; } = [];

        public ImmutableArray<Diagnostic> GetDiagnostics(Compilation compilation, SyntaxTree? tree)
        {
            Assert.Null(tree);
            if (++Checks == 1)
                return source;
            Plugin = compilation;
            return plugin;
        }

        public MacroLoweringServices GetModel(Compilation compilation, SyntaxTree tree)
        {
            Assert.Equal("Test.MacroSignatures", compilation.AssemblyName);
            Assert.Same(tree, compilation.SyntaxTrees[Models.Count]);
            Models.Add(tree);
            return this;
        }

        public Symbol? GetDeclaredSymbol(SyntaxNode declaration) => null;
        public EmitResult Emit(Compilation compilation, Stream image) => throw new NotSupportedException();
    }
}
