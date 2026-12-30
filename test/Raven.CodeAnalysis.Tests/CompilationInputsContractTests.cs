using Mono.Cecil;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class CompilationInputsContractTests
{
    private static SyntaxTree Submission(SourceCodeKind kind = SourceCodeKind.Script)
        => SyntaxTree.ParseText("let answer = 42", new ParseOptions { Kind = kind });

    [Fact, Trait("Target", "DotNet")]
    public void DotNetDefaultAndExplicitReferenceOverloadsPreserveCoreSelection()
    {
        Assert.Equal("assembly", Compilation.Create(null).AssemblyName);
        var empty = Compilation.Create(" ");
        Assert.Equal("assembly", empty.AssemblyName);
        Assert.Equal(TargetPlatform.DotNet, empty.Options.TargetPlatform);
        Assert.Empty(empty.References);
        Assert.Empty(empty.GeneratorDiagnostics);
        Assert.False(empty.IsSubmission);
        Assert.Null(empty.ScriptCompilationInfo);

        var implicitCore = Compilation.Create("Example", [], Array.Empty<MetadataReference>());
        var reference = Assert.IsType<PortableExecutableReference>(Assert.Single(implicitCore.References));
        Assert.Equal(typeof(object).Assembly.Location, reference.FilePath);
        var explicitCore = Compilation.Create("Example", [], [], [], CompilationOptions.DotNet);
        Assert.Empty(explicitCore.References);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrExplicitMetadataDoesNotAcquireHostReferences()
    {
        var compilation = Compilation.Create("Library", [], [], CompilationOptions.NeoCLR);
        Assert.Empty(compilation.References);
        Assert.Equal(TargetPlatform.NeoCLR, compilation.WithAssemblyName("Renamed").Options.TargetPlatform);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrTargetSwitchRejectsDotNetDeclarationReuse()
    {
        var tree = SyntaxTree.ParseText("class Item {}");
        var node = tree.GetRoot().Members.Single();
        var original = Compilation.Create("Original", [tree]);
        var switched = Compilation.Create("Switched", [tree], original.Options.WithTargetPlatform(TargetPlatform.NeoCLR));
        Assert.True(original.DeclarationTable.TryGetDeclKey(node, out var originalKey));
        Assert.False(switched.TryAdoptDeclarationReuseFrom(original));
        Assert.True(switched.DeclarationTable.TryGetDeclKey(node, out var targetKey));
        Assert.NotSame(originalKey, targetKey);
    }

    [Fact, Trait("Target", "Shared")]
    public void CopiesRetainInputsAndKeepMacroTreesSeparate()
    {
        var first = SyntaxTree.ParseText("class First {}");
        var second = SyntaxTree.ParseText("class Second {}");
        var macro = SyntaxTree.ParseText("class Extra {}");
        var reference = MetadataReference.CreateFromFile("example.dll");
        var original = Compilation.Create("Original", [first]);
        var updated = original.AddSyntaxTrees(second).AddMacroSyntaxTrees(macro)
            .AddReferences(reference).WithAssemblyName(null);

        Assert.Single(original.SyntaxTrees);
        Assert.Empty(original.MacroSyntaxTrees);
        Assert.Empty(original.References);
        Assert.Equal("assembly", updated.AssemblyName);
        Assert.Same(original.Options, updated.Options);
        Assert.Equal(new[] { first, second }, updated.SyntaxTrees);
        Assert.Same(macro, Assert.Single(updated.MacroSyntaxTrees));
        Assert.Same(reference, Assert.Single(updated.References));
        Assert.Same(updated, Assert.IsType<CompilationReference>(updated.ToMetadataReference()).Compilation);
    }

    [Fact, Trait("Target", "Shared")]
    public void WholeMacroFilesAndOrdinaryTreesKeepTheirOrderAndIdentity()
    {
        var first = SyntaxTree.ParseText("class First {}");
        var second = SyntaxTree.ParseText("func Second() -> int => 2");
        var marked = SyntaxTree.ParseText("[LocalMacro] class Helper {}");
        var plugin = SyntaxTree.ParseText("[assembly: RavenCompilerPlugin]\nclass Plugin {}");
        var original = Compilation.Create("Original", [first]).AddMacroSyntaxTrees(marked);
        var updated = original.AddSyntaxTreesWithLocalMacros(plugin, second);

        Assert.Equal(new[] { first, second }, updated.SyntaxTrees);
        Assert.Equal(new[] { marked, plugin }, updated.MacroSyntaxTrees);
        Assert.Empty(updated.References);
        Assert.Same(first, Assert.Single(original.SyntaxTrees));
        Assert.Same(marked, Assert.Single(original.MacroSyntaxTrees));
    }

    [Fact, Trait("Target", "DotNet")]
    public void MixedFilesAddMacroContractsOnceAndPreserveSubmissionInputs()
    {
        var mixed = SyntaxTree.ParseText("[LocalMacro] class Helper {}\nclass Consumer {}", path: "mixed.rvn");
        var original = Compilation.CreateScriptCompilation("Script", Submission(), options: CompilationOptions.DotNet);
        var dependency = Compilation.Create("Dependency").ToMetadataReference();
        var updated = original.AddReferences(dependency).AddSyntaxTreesWithLocalMacros(mixed);
        Assert.Same(original.ScriptCompilationInfo, updated.ScriptCompilationInfo);
        Assert.Same(original.Options, updated.Options);
        Assert.Same(original.SyntaxTrees[0], updated.SyntaxTrees[0]);
        Assert.Equal(2, updated.SyntaxTrees.Length);
        var consumer = updated.SyntaxTrees[1];
        var macro = Assert.Single(updated.MacroSyntaxTrees);
        Assert.Equal(mixed.FilePath, macro.FilePath);
        Assert.Equal(mixed.FilePath, consumer.FilePath);
        Assert.Contains("class Helper", macro.GetText()!.ToString());
        Assert.DoesNotContain("class Consumer", macro.GetText()!.ToString());
        Assert.Contains("class Consumer", consumer.GetText()!.ToString());
        Assert.DoesNotContain("class Helper", consumer.GetText()!.ToString());
        var contracts = typeof(IMacroDefinition).Assembly.Location;
        Assert.Collection(updated.References,
            item => Assert.Same(dependency, item),
            item => Assert.Equal(contracts, Assert.IsType<PortableExecutableReference>(item).FilePath));

        var again = updated.AddSyntaxTreesWithLocalMacros(mixed);
        Assert.Equal(updated.References.ToArray(), again.References.ToArray());
        Assert.Equal(2, again.MacroSyntaxTrees.Length);
        Assert.Empty(original.References);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetMacroInputsPreserveExplicitOrderAndAppendTheLocalPartition()
    {
        var first = MacroReference.CreateFromImage([1], "first");
        var second = MacroReference.CreateFromImage([2], "second");
        var local = MacroReference.CreateFromImage([3], "local");
        var empty = Compilation.Create("Consumer");
        Assert.True(empty.GetActiveMacroReferences(null).IsEmpty);
        Assert.Same(local, Assert.Single(empty.GetActiveMacroReferences(local)));

        var original = empty.AddMacroReferences(first);
        var updated = original.AddMacroReferences(second).AddMacroReferences().WithAssemblyName("Copy");
        Assert.Same(first, Assert.Single(original.GetActiveMacroReferences(null)));
        Assert.Collection(updated.GetActiveMacroReferences(local),
            item => Assert.Same(first, item),
            item => Assert.Same(second, item),
            item => Assert.Same(local, item));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetMacroDiscoverySkipsUnmarkedAndAlreadySelectedPluginPaths()
    {
        var path = Path.Combine(Path.GetTempPath(), Guid.NewGuid() + ".dll");
        try
        {
            using (var assembly = AssemblyDefinition.CreateAssembly(
                new AssemblyNameDefinition("Plugin", new Version(1, 0)), "Plugin", ModuleKind.Dll))
            {
                var marker = typeof(RavenCompilerPluginAttribute).GetConstructor(Type.EmptyTypes)!;
                assembly.CustomAttributes.Add(new CustomAttribute(assembly.MainModule.ImportReference(marker)));
                assembly.Write(path);
            }

            var plugin = MetadataReference.CreateFromFile(path);
            var compilation = Compilation.Create("Consumer").AddReferences(
                Compilation.Create("Dependency").ToMetadataReference(),
                MetadataReference.CreateFromFile(typeof(object).Assembly.Location),
                MetadataReference.CreateFromFile(path + ".missing"), plugin, plugin);
            var local = MacroReference.CreateFromImage([1], "local");
            Assert.Collection(compilation.GetActiveMacroReferences(local),
                item => Assert.Equal(Path.GetFullPath(path), item.Display),
                item => Assert.Same(local, item));

            var supplied = MacroReference.CreateFromFile(path);
            var explicitPlugin = compilation.AddMacroReferences(supplied);
            Assert.Same(supplied, Assert.Single(explicitPlugin.GetActiveMacroReferences(null)));
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(SourceCodeKind.Script)]
    [InlineData(SourceCodeKind.Interactive)]
    public void SubmissionsKeepPreviousReferencesInOrderAndAvoidDuplicates(SourceCodeKind kind)
    {
        var options = CompilationOptions.DotNet;
        var first = Compilation.CreateScriptCompilation(null, Submission(kind), options: options);
        Assert.Equal("assembly", first.AssemblyName);
        var emitted = MetadataReference.CreateFromFile("first.dll");
        var second = Compilation.CreateScriptCompilation("Second", Submission(kind), options: options,
            previousScriptCompilation: first, previousScriptCompilationReference: emitted);
        var third = Compilation.CreateScriptCompilation("Third", Submission(kind), options: options,
            previousScriptCompilation: second);
        Assert.True(first.IsSubmission);
        Assert.Null(first.ScriptCompilationInfo!.PreviousScriptCompilation);
        Assert.Same(first, second.ScriptCompilationInfo!.PreviousScriptCompilation);
        Assert.Same(emitted, second.ScriptCompilationInfo.PreviousScriptCompilationReference);
        Assert.Collection(third.References,
            item => Assert.Same(second, Assert.IsType<CompilationReference>(item).Compilation),
            item => Assert.Same(emitted, item));
        var duplicate = Compilation.CreateScriptCompilation("Next", Submission(kind), [emitted], options,
            previousScriptCompilation: first, previousScriptCompilationReference: emitted);
        Assert.Same(emitted, Assert.Single(duplicate.References));
        var copy = third.AddSyntaxTrees(SyntaxTree.ParseText("class Helper {}"));
        Assert.Same(third.ScriptCompilationInfo, copy.ScriptCompilationInfo);
        Assert.Throws<ArgumentException>("syntaxTrees", () => third.AddSyntaxTrees(Submission()));
    }

    [Fact, Trait("Target", "Shared")]
    public void InvalidSubmissionInputsIdentifyTheOffendingArgument()
    {
        Assert.Throws<ArgumentNullException>("syntaxTree", () => Compilation.CreateScriptCompilation("Test", null!));
        Assert.Throws<ArgumentException>("syntaxTrees", () =>
            Compilation.CreateScriptCompilation("Test", SyntaxTree.ParseText("class Example {}")));
        Assert.Throws<ArgumentException>("previousScriptCompilation", () =>
            Compilation.CreateScriptCompilation("Test", Submission(), previousScriptCompilation: Compilation.Create("NotScript")));
        Assert.Throws<ArgumentException>("previousScriptCompilationReference", () =>
            Compilation.CreateScriptCompilation("Test", Submission(),
                previousScriptCompilationReference: MetadataReference.CreateFromFile("first.dll")));
    }
}
