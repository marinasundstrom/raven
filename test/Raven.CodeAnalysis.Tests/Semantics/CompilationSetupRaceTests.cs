using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class CompilationSetupRaceTests
{
    [Theory]
    [InlineData(nameof(Compilation.Assembly))]
    [InlineData(nameof(Compilation.Module))]
    [InlineData(nameof(Compilation.ReferencedAssemblySymbols))]
    public void DotNetContainerPropertiesInitializeFreshCompilation(string first)
    {
        var compilation = Compilation.Create("Test").AddReferences(TestMetadataReferences.Default);
        switch (first)
        {
            case nameof(Compilation.Assembly):
                Assert.NotNull(compilation.Assembly);
                break;
            case nameof(Compilation.Module):
                Assert.NotNull(compilation.Module);
                break;
            case nameof(Compilation.ReferencedAssemblySymbols):
                Assert.NotEmpty(compilation.ReferencedAssemblySymbols);
                break;
        }

        Assert.Same(compilation.Module, Assert.Single(compilation.Assembly.Modules));
        Assert.Same(compilation.Assembly, compilation.Module.ContainingAssembly);
    }

    [Fact]
    public void DotNetReferenceLookupCanBeTheFirstCompilationQuery()
    {
        var reference = MetadataReference.CreateFromFile(typeof(object).Assembly.Location);
        var compilation = Compilation.Create("Test").AddReferences(reference);
        var assembly = Assert.IsAssignableFrom<AssemblySymbol>(compilation.GetAssemblyOrModuleSymbol(reference));
        Assert.Same(assembly, compilation.GetAssemblyOrModuleSymbol(reference));
        Assert.Contains(assembly, compilation.ReferencedAssemblySymbols);
    }

    [Fact]
    public async Task DotNetGlobalNamespaceWaitsForReferenceImport()
    {
        var source = Compilation.Create("Reference").AddReferences(TestMetadataReferences.Default);
        source.EnsureSetup();
        using var importing = new ManualResetEventSlim();
        using var resume = new ManualResetEventSlim();
        using var reading = new ManualResetEventSlim();
        var reference = new CallbackReference(_ =>
        {
            importing.Set();
            Assert.True(resume.Wait(TimeSpan.FromSeconds(15)));
            return source.Assembly;
        });
        var compilation = Compilation.Create("Test").AddReferences(TestMetadataReferences.Default).AddReferences(reference);
        var setup = Task.Run(compilation.EnsureSetup);
        try
        {
            Assert.True(importing.Wait(TimeSpan.FromSeconds(10)));
            var reader = Task.Run(() =>
            {
                reading.Set();
                return compilation.GlobalNamespace;
            });
            Assert.True(reading.Wait(TimeSpan.FromSeconds(10)));
            var premature = await Task.WhenAny(reader, Task.Delay(150)) == reader;
            resume.Set();
            await setup;
            var root = Assert.IsType<MergedNamespaceSymbol>(await reader);
            Assert.Same(compilation.GlobalNamespace, root);
            Assert.Contains(compilation.SourceGlobalNamespace, root.GetMergedNamespaces());
            Assert.Contains(source.SourceGlobalNamespace, root.GetMergedNamespaces());
            Assert.False(premature);
        }
        finally
        {
            resume.Set();
            await setup;
        }
    }

    [Theory]
    [InlineData("ordinary")]
    [InlineData("preferred")]
    [InlineData("public")]
    public void DotNetReferenceMissDuringImportDoesNotHideLaterAssemblies(string query)
    {
        var source = Compilation.Create("First").AddReferences(TestMetadataReferences.Default);
        var core = typeof(object).Assembly;
        NamedTypeSymbol? Lookup(Compilation owner) => query switch
        {
            "public" => owner.GetTypeByMetadataName("System.String"),
            "preferred" => owner.GetTypeByMetadataName("System.String", core.GetName().Name!),
            _ => owner.TryGetMetadataReferenceTypeByMetadataName("System.String")
        };

        var first = new CallbackReference(owner =>
        {
            Assert.Null(Lookup(owner));
            return source.Assembly;
        });
        var compilation = Compilation.Create("Consumer").AddReferences(first, MetadataReference.CreateFromFile(core.Location));
        compilation.EnsureSetup();
        Assert.NotNull(Lookup(compilation));
    }

    [Fact]
    public void DotNetRetryRecreatesImportedAssemblyAfterLaterReferenceFails()
    {
        var original = Compilation.Create("Original").AddReferences(TestMetadataReferences.Default);
        var replacement = Compilation.Create("Replacement").AddReferences(TestMetadataReferences.Default);
        var last = Compilation.Create("Last").AddReferences(TestMetadataReferences.Default);
        var imports = 0;
        var attempts = 0;
        var first = new CallbackReference(_ => ++imports == 1 ? original.Assembly : replacement.Assembly);
        var second = new CallbackReference(_ => ++attempts == 1 ? throw new InvalidOperationException("import") : last.Assembly);
        var compilation = Compilation.Create("Consumer").AddReferences(first, second);

        Assert.Throws<InvalidOperationException>(compilation.EnsureSetup);
        Assert.Same(replacement.Assembly, compilation.GetAssemblyOrModuleSymbol(first));
        Assert.DoesNotContain(original.Assembly, compilation.ReferencedAssemblySymbols);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetSpecialTypeMissDuringImportDoesNotHideTheCoreLibrary(bool first)
    {
        var source = Compilation.Create("Source").AddReferences(TestMetadataReferences.Default);
        var probe = new CallbackReference(owner =>
        {
            Assert.Equal(TypeKind.Error, owner.GetSpecialType(SpecialType.System_String).TypeKind);
            return source.Assembly;
        });
        var compilation = Compilation.Create("Consumer");
        if (!first)
            compilation = compilation.AddReferences(new CallbackReference(_ => Compilation.Create("Earlier").AddReferences(TestMetadataReferences.Default).Assembly));
        compilation = compilation.AddReferences(probe, MetadataReference.CreateFromFile(typeof(object).Assembly.Location));

        var result = compilation.GetSpecialType(SpecialType.System_String);
        Assert.Equal(SpecialType.System_String, result.SpecialType);
        Assert.Same(result, compilation.GetSpecialType(SpecialType.System_String));
    }

    private sealed class CallbackReference(Func<Compilation, AssemblySymbol> create) : MetadataReference, ISemanticMetadataReference
    {
        public string? Validate(Compilation compilation) => null;
        public AssemblySymbol CreateAssemblySymbol(Compilation compilation) => create(compilation);
        public override bool Equals(object? obj) => ReferenceEquals(this, obj);
        public override bool Equals(MetadataReference? other) => ReferenceEquals(this, other);
        public override int GetHashCode() => RuntimeHelpers.GetHashCode(this);
    }
}
