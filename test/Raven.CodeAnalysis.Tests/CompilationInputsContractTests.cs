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
