using System.Reflection;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Tests;

public sealed partial class DotNetMetadataResolutionTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void FailedPathLoadCanResolveSuppliedFallbackIdentity(bool corrupt)
    {
        var valid = CreateAssembly("valid.dll", "1.0.0.0", "Valid");
        var session = DotNetMetadataSession.Create(
            DotNetMetadataReferenceSet.Create([typeof(object).Assembly.Location, valid]), typeof(object).Assembly.GetName().Name);
        var unavailable = Path.Combine(_directory, "unavailable.dll");
        if (corrupt)
            File.WriteAllText(unavailable, "not a managed assembly");

        var assembly = session.LoadFromPath(unavailable, AssemblyName.GetAssemblyName(valid));

        Assert.NotNull(assembly.GetType("Contracts.Valid"));
    }

    [Fact]
    public void ReusedSessionKeepsLoadedImageWhileReplacementGetsANewSession()
    {
        var path = CreateAssembly("input.dll", "1.0.0.0", "Original");
        var first = OpenSession([path]);
        var original = first.LoadFromPath(path, null);
        var reused = OpenSession([path], first);
        Assert.Same(first, reused);

        File.Delete(path);
        Assert.Same(original, reused.LoadFromPath(path, null));
        Assert.NotSame(first, OpenSession([path], first));

        CreateAssembly("input.dll", "1.0.0.0", "Replacement");
        File.SetLastWriteTimeUtc(path, DateTime.UtcNow.AddSeconds(5));
        var updated = OpenSession([path], first);
        Assert.NotSame(first, updated);
        var replacement = updated.LoadFromPath(path, null);
        Assert.NotNull(replacement.GetType("Contracts.Replacement"));
        Assert.Null(replacement.GetType("Contracts.Original"));
        Assert.NotNull(original.GetType("Contracts.Original"));
    }

    [Fact]
    public void ReusedSessionSkipsRepeatedScansOfUnmarkedImages()
    {
        var path = CreateAssembly("candidate.dll", "1.0.0.0", "Plain");
        var first = OpenSession([path]);
        first.LoadFromPath(path, null);
        Assert.False(first.HasCompilerPluginMarker(path));

        var reused = OpenSession([path], first);
        Assert.Same(first, reused);
        var before = GC.GetAllocatedBytesForCurrentThread();
        var found = false;
        for (var i = 0; i < 100; i++)
            found |= reused.HasCompilerPluginMarker(path);
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
        Assert.False(found);
        Assert.Equal(0, allocated);
    }

    [Fact]
    public void CompilationRediscoversPluginAfterReplacementAtSamePath()
    {
        var path = CreateAssembly("candidate.dll", "1.0.0.0", "Plain");
        var reference = MetadataReference.CreateFromFile(path);
        var core = MetadataReference.CreateFromFile(typeof(object).Assembly.Location);
        var options = CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary);
        Compilation Create() => Compilation.Create("Consumer", [], [core, reference], options);

        var original = Create();
        Assert.Empty(original.MacroReferences);
        var edited = Create();
        edited.AdoptIncrementalReuseFrom(original);
        Assert.Empty(edited.MacroReferences);

        WritePlugin(path);
        File.SetLastWriteTimeUtc(path, DateTime.UtcNow.AddSeconds(5));
        var marked = Create();
        marked.AdoptIncrementalReuseFrom(edited);
        Assert.Equal(path, Assert.Single(marked.MacroReferences).Display);
        Assert.Empty(edited.MacroReferences);

        CreateAssembly("candidate.dll", "1.0.0.0", "PlainAgain");
        File.SetLastWriteTimeUtc(path, DateTime.UtcNow.AddSeconds(10));
        var plain = Create();
        plain.AdoptIncrementalReuseFrom(marked);
        Assert.Empty(plain.MacroReferences);
        Assert.Equal(path, Assert.Single(marked.MacroReferences).Display);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FailedMarkerScanIsRetryableForLoadedImage(bool missing)
    {
        var path = CreateAssembly("candidate.dll", "1.0.0.0", "Original");
        var session = OpenSession([path]);
        session.LoadFromPath(path, null);
        if (missing)
            File.Delete(path);
        else
            File.WriteAllText(path, "invalid PE");

        Assert.False(session.HasCompilerPluginMarker(path));
        WritePlugin(path);
        Assert.True(session.HasCompilerPluginMarker(path));
        File.Delete(path);
        Assert.False(session.HasCompilerPluginMarker(path));
    }

    [Fact]
    public void UntrackedPluginProbeDoesNotRememberAnUnmarkedFile()
    {
        var path = CreateAssembly("candidate.dll", "1.0.0.0", "Plain");
        var session = OpenSession([]);
        session.LoadFromPath(path, null);
        Assert.False(session.HasCompilerPluginMarker(path));
        WritePlugin(path);
        Assert.True(session.HasCompilerPluginMarker(path));
    }

    private static void WritePlugin(string path)
    {
        using var assembly = Mono.Cecil.AssemblyDefinition.CreateAssembly(
            new Mono.Cecil.AssemblyNameDefinition(AssemblySimpleName, new Version(1, 0)),
            AssemblySimpleName, Mono.Cecil.ModuleKind.Dll);
        var marker = typeof(Raven.CodeAnalysis.Macros.RavenCompilerPluginAttribute).GetConstructor(Type.EmptyTypes)!;
        assembly.CustomAttributes.Add(new Mono.Cecil.CustomAttribute(assembly.MainModule.ImportReference(marker)));
        assembly.Write(path);
    }

    [Fact]
    public void IdentityFallbackDoesNotPopulateTheFailedPath()
    {
        var bad = Path.Combine(_directory, "bad.dll");
        File.WriteAllText(bad, "invalid");
        var valid = CreateAssembly("other.dll", "1.0.0.0", "Other");
        var session = OpenSession([bad, valid]);
        var fallback = session.LoadFromPath(bad, AssemblyName.GetAssemblyName(valid));

        Assert.NotNull(fallback.GetType("Contracts.Other"));
        Assert.Throws<BadImageFormatException>(() => session.LoadFromPath(bad, null));
    }

    [Fact]
    public void MissingPathWithoutFallbackReportsMissingFile()
    {
        var session = DotNetMetadataSession.Create(
            DotNetMetadataReferenceSet.Create([typeof(object).Assembly.Location]), typeof(object).Assembly.GetName().Name);

        Assert.Throws<FileNotFoundException>(() => session.LoadFromPath(Path.Combine(_directory, "missing.dll"), null));
    }

    [Fact]
    public void MalformedPathWithoutFallbackReportsInvalidImage()
    {
        var corrupt = Path.Combine(_directory, "corrupt.dll");
        File.WriteAllText(corrupt, "not a managed assembly");
        var session = DotNetMetadataSession.Create(
            DotNetMetadataReferenceSet.Create([typeof(object).Assembly.Location]), typeof(object).Assembly.GetName().Name);

        Assert.Throws<BadImageFormatException>(() => session.LoadFromPath(corrupt, null));
    }

    public interface IRow<T> { }
    public sealed class Row : IRow<string?> { }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MetadataSessionRetainsCapturedInterfacesAfterDeletingTheInput(bool loadByName)
    {
        var path = Path.Combine(_directory, "row.dll");
        File.Copy(typeof(Row).Assembly.Location, path);
        var references = DotNetMetadataReferenceSet.Create([typeof(object).Assembly.Location, Assembly.Load("System.Runtime").Location, path]);
        var session = DotNetMetadataSession.Create(references, typeof(object).Assembly.GetName().Name);
        var assembly = loadByName ? session.LoadFromAssemblyName(AssemblyName.GetAssemblyName(path))
            : session.LoadFromPath(path, null);
        File.Delete(path);
        var row = assembly.GetType(typeof(Row).FullName!, true)!.GetTypeInfo();
        var declaration = Assert.Single(session.ReadInterfaces(row));
        Assert.Equal(row.GetInterfaces().Single(), declaration.Type);
        Assert.Contains((byte)2, declaration.NullableFlags);
    }

    [Fact]
    public void ReuseRequiresMatchingCoreNameAndCapturedInputs()
    {
        var name = typeof(object).Assembly.GetName().Name!;
        string[] paths = [typeof(object).Assembly.Location];
        var inputs = DotNetMetadataInputSnapshot.Capture(paths, null);
        var references = DotNetMetadataReferenceSet.Create(paths);
        var session = DotNetMetadataSession.Create(references, name, inputs);
        Assert.True(session.CanReuse(DotNetMetadataInputSnapshot.Capture(paths, null), name));
        Assert.False(session.CanReuse(inputs, "Different"));
        Assert.False(session.CanReuse(DotNetMetadataInputSnapshot.Capture([], null), name));
        Assert.False(DotNetMetadataSession.Create(references, name).CanReuse(inputs, name));
        Assert.Equal(name, session.CoreAssembly.GetName().Name);
    }
}
