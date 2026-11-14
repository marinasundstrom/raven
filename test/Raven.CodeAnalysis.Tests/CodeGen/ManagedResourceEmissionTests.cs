using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;
using System.Text;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ManagedResourceEmissionTests
{
    [Fact]
    public void ResourceProviderFailureIsNotAttributedToTheLastEmittedMethod()
    {
        var compilation = Compilation.Create("ResourceFailure", [SyntaxTree.ParseText("class Marker { }")],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var failure = new IOException("Resource could not be read.");
        var options = new EmitOptions().WithManifestResources([
            new ResourceDescription("missing", () => throw failure, true)]);
        using var image = new MemoryStream();
        Assert.Same(failure, Assert.Throws<IOException>(() => compilation.Emit(image, null, options)));
        Assert.True(image.CanWrite);
    }

    [Theory]
    [InlineData(false, false, false)]
    [InlineData(true, false, false)]
    [InlineData(false, true, false)]
    [InlineData(true, true, false)]
    [InlineData(false, false, true)]
    [InlineData(true, false, true)]
    public void ResourcesSurviveFinalPeRewritingAndPdbEmission(bool debug, bool retarget, bool selectedCore)
    {
        var compilationOptions = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var references = TestMetadataReferences.Default;
        if (selectedCore)
        {
            compilationOptions = compilationOptions.WithMetadataImportOptions(new MetadataImportOptions("System.Runtime"))
                .WithTargetCoreAssemblyName("System.Runtime");
            references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
                .Select(MetadataReference.CreateFromFile).ToArray();
        }
        var compilation = Compilation.Create("ResourceFixture", [SyntaxTree.ParseText("class Marker { }")], references, compilationOptions);
        var opened = new List<TrackedStream>();
        var bytes = new byte[] { 0, 1, 2, 255, 0, 7, 8, 9, 10 };
        var resources = new[] {
            new ResourceDescription("catalog.json", () => { var stream = new TrackedStream(Encoding.UTF8.GetBytes("{\"version\":1}")); opened.Add(stream); return stream; }, true),
            new ResourceDescription("private.data", () => { var stream = new TrackedStream(bytes); opened.Add(stream); return stream; }, false),
            new ResourceDescription("empty", () => new MemoryStream(), true)
        };
        var options = new EmitOptions().WithManifestResources(resources);
        if (retarget)
            options = options.WithTargetCoreLibraryIdentity(new AssemblyName("System.Runtime, Version=10.0.0.0, Culture=neutral, PublicKeyToken=b03f5f7f11d50a3a"));
        for (var run = 0; run < 2; run++)
        {
            using var image = new MemoryStream();
            using var pdb = new MemoryStream();
            var result = compilation.Emit(image, debug ? pdb : null, options);
            Assert.True(result.Success, string.Join("; ", result.Diagnostics));
            Assert.True(image.CanWrite);
            Assert.True(pdb.CanWrite);
            if (debug) Assert.True(pdb.Length > 0);
            using var pe = new PEReader(new MemoryStream(image.ToArray()));
            var metadata = pe.GetMetadataReader();
            Assert.Equal(3, metadata.ManifestResources.Count);
            Assert.Contains(metadata.ManifestResources.Select(metadata.GetManifestResource), resource =>
                metadata.GetString(resource.Name) == "private.data" && resource.Attributes == ManifestResourceAttributes.Private);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            Assert.Equal(new[] { "catalog.json", "empty", "private.data" }, loaded.Assembly.GetManifestResourceNames().Order());
            using var text = new StreamReader(loaded.Assembly.GetManifestResourceStream("catalog.json")!);
            Assert.Equal("{\"version\":1}", text.ReadToEnd());
            using var binary = loaded.Assembly.GetManifestResourceStream("private.data")!;
            using var copy = new MemoryStream();
            binary.CopyTo(copy);
            Assert.Equal(bytes, copy.ToArray());
            using var empty = loaded.Assembly.GetManifestResourceStream("empty")!;
            Assert.Equal(0, empty.Length);
        }
        Assert.Equal(4, opened.Count);
        Assert.All(opened, stream => Assert.True(stream.Disposed));
    }

    [Fact]
    public void OptionsCopyResourcesAndPreserveThemAcrossOtherOptions()
    {
        var resource = new ResourceDescription("data", () => throw new InvalidOperationException("must remain lazy"), true);
        var input = new[] { resource };
        var original = new EmitOptions();
        var options = original.WithManifestResources(input);
        input[0] = new ResourceDescription("other", () => new MemoryStream(), false);
        Assert.Empty(original.ManifestResources);
        Assert.Same(resource, Assert.Single(options.ManifestResources));
        Assert.Same(resource, Assert.Single(options.WithBackend(null).WithTargetCoreLibraryIdentity(new AssemblyName("Core")).ManifestResources));
        Assert.Throws<ArgumentException>(() => options.WithManifestResources([resource, resource]));
        Assert.Throws<ArgumentException>(() => options.WithManifestResources([null!]));
        Assert.Throws<ArgumentNullException>(() => options.WithManifestResources(null!));
        Assert.Empty(options.WithManifestResources([]).ManifestResources);
    }

    private sealed class TrackedStream(byte[] bytes) : MemoryStream(bytes)
    {
        internal bool Disposed { get; private set; }
        public override bool CanSeek => false;
        public override long Length => throw new NotSupportedException();
        public override long Position { get => throw new NotSupportedException(); set => throw new NotSupportedException(); }
        protected override void Dispose(bool disposing) { Disposed = true; base.Dispose(disposing); }
    }
}
