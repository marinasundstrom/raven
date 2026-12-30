using Mono.Cecil;

using Raven.CodeAnalysis.CodeGen;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class CompilationReferenceAssemblyResolverContractTests
{
    [Fact]
    public void MixedFrameworkInputsSkipNativeLibrariesAndResolveManagedReferences()
    {
        WithDirectory(directory =>
        {
            var native = WriteReference("unmanaged"u8.ToArray(), Path.Combine(directory, "aspnetcorev2_inprocess.dll"));
            var version = new Version(1, 0, 0, 0);
            var managed = WriteReference(AssemblyImage("Web", version, "Api"), Path.Combine(directory, "Web.dll"));

            using var resolver = new CompilationReferenceAssemblyResolver([native, managed]);

            Assert.Equal("Web", Assert.Single(resolver.TargetReferences).Key);
            Assert.Equal("Web", resolver.Resolve(new AssemblyNameReference("Web", version)).Name.Name);
        });
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExplicitReferenceUsesIdentityRatherThanFileNameAndReusesDefinition(bool imageBacked)
    {
        WithDirectory(directory =>
        {
            var path = Path.Combine(directory, "payload.bin");
            var bytes = AssemblyImage("ExternalDefaults", new Version(1, 0, 0, 0), "First");
            var reference = imageBacked ? MetadataReference.CreateFromImage(bytes, path) : WriteReference(bytes, path);
            using var resolver = new CompilationReferenceAssemblyResolver([reference]);
            var identity = new AssemblyNameReference("ExternalDefaults", new Version(1, 0, 0, 0));
            var result = resolver.Resolve(identity, new ReaderParameters());
            Assert.Equal("ExternalDefaults", result.Name.Name);
            Assert.Contains(result.MainModule.Types, type => type.Name == "First");
            Assert.Same(result, resolver.Resolve(identity));
            Assert.Same(result, resolver.Resolve(new AssemblyNameReference("externaldefaults", new Version(1, 0, 0, 0)), new ReaderParameters()));
            Assert.Same(resolver, result.MainModule.AssemblyResolver);
        });
    }

    [Fact]
    public void SharedFrameworkOnlySupplementsExplicitTargetIdentities()
    {
        WithDirectory(directory =>
        {
            var pack = Directory.CreateDirectory(Path.Combine(directory, "packs", "Example.Ref", "1.2.3", "ref", "net11.0"));
            var shared = Directory.CreateDirectory(Path.Combine(directory, "shared", "Example", "1.2.3"));
            var version = new Version(1, 0, 0, 0);
            var runtime = new Version(2, 0, 0, 0);
            var facade = WriteReference(AssemblyImage("Facade", version, "Api"), Path.Combine(pack.FullName, "Facade.dll"));
            var explicitReference = WriteReference(AssemblyImage("Selected", version, "Api"), Path.Combine(directory, "renamed.bin"));
            WriteReference(AssemblyImage("Selected", runtime, "Implementation"), Path.Combine(shared.FullName, "Selected.dll"));
            WriteReference(AssemblyImage("Private", runtime, "Implementation"), Path.Combine(shared.FullName, "Internal.dll"));
            File.WriteAllText(Path.Combine(shared.FullName, "Native.dll"), "not a managed assembly");

            using var resolver = new CompilationReferenceAssemblyResolver([facade, explicitReference]);
            Assert.Equal(3, resolver.TargetReferences.Count);
            Assert.Equal(version, resolver.TargetReferences["Facade"].Version);
            Assert.Equal(version, resolver.TargetReferences["Selected"].Version);
            Assert.Equal(runtime, resolver.TargetReferences["Private"].Version);
        });
    }

    [Fact]
    public void DuplicateIdentitiesKeepFirstSuppliedReference()
    {
        WithDirectory(directory =>
        {
            var first = WriteReference(AssemblyImage("Duplicate", new Version(1, 0, 0, 0), "First"), Path.Combine(directory, "first.bin"));
            var second = WriteReference(AssemblyImage("Duplicate", new Version(1, 0, 0, 0), "Second"), Path.Combine(directory, "second.bin"));
            using var resolver = new CompilationReferenceAssemblyResolver([first, second]);
            var result = resolver.Resolve(new AssemblyNameReference("Duplicate", new Version(1, 0, 0, 0)));
            Assert.Contains(result.MainModule.Types, type => type.Name == "First");
            Assert.DoesNotContain(result.MainModule.Types, type => type.Name == "Second");
        });
    }

    [Fact]
    public void VersionsResolveIndependentlyAndResolversDoNotShareDefinitions()
    {
        WithDirectory(directory =>
        {
            var first = WriteReference(AssemblyImage("Versioned", new Version(1, 0, 0, 0), "First"), Path.Combine(directory, "v1.bin"));
            var second = WriteReference(AssemblyImage("Versioned", new Version(2, 0, 0, 0), "Second"), Path.Combine(directory, "v2.bin"));
            using var resolver = new CompilationReferenceAssemblyResolver([first, second]);
            Assert.Equal(new Version(1, 0, 0, 0), resolver.TargetReferences["versioned"].Version);
            using var other = new CompilationReferenceAssemblyResolver([first]);
            var v1 = resolver.Resolve(new AssemblyNameReference("Versioned", new Version(1, 0, 0, 0)));
            var v2 = resolver.Resolve(new AssemblyNameReference("Versioned", new Version(2, 0, 0, 0)));
            Assert.Equal(new Version(1, 0, 0, 0), v1.Name.Version);
            Assert.Equal(new Version(2, 0, 0, 0), v2.Name.Version);
            Assert.NotSame(v1, v2);
            Assert.NotSame(v1, other.Resolve(new AssemblyNameReference("Versioned", new Version(1, 0, 0, 0))));
        });
    }

    [Fact]
    public void UnmappedIdentityUsesInheritedSearchDirectories()
    {
        WithDirectory(directory =>
        {
            WriteReference(AssemblyImage("Fallback", new Version(1, 0, 0, 0), "Found"), Path.Combine(directory, "Fallback.dll"));
            using var resolver = new CompilationReferenceAssemblyResolver([]);
            resolver.AddSearchDirectory(directory);
            var result = resolver.Resolve(new AssemblyNameReference("Fallback", new Version(1, 0, 0, 0)));
            Assert.Contains(result.MainModule.Types, type => type.Name == "Found");
        });
    }

    [Fact]
    public void FailedReferenceReadDoesNotPublishSuccessfulResolution()
    {
        WithDirectory(directory =>
        {
            var path = Path.Combine(directory, "payload.bin");
            var bytes = AssemblyImage("Retry", new Version(1, 0, 0, 0), "Restored");
            var reference = WriteReference(bytes, path);
            using var resolver = new CompilationReferenceAssemblyResolver([reference]);
            File.Delete(path);
            var identity = new AssemblyNameReference("Retry", new Version(1, 0, 0, 0));
            Assert.Throws<FileNotFoundException>(() => resolver.Resolve(identity));
            File.WriteAllBytes(path, bytes);
            Assert.Contains(resolver.Resolve(identity).MainModule.Types, type => type.Name == "Restored");
        });
    }

    private static PortableExecutableReference WriteReference(byte[] image, string path)
    {
        File.WriteAllBytes(path, image);
        return MetadataReference.CreateFromFile(path);
    }

    private static byte[] AssemblyImage(string name, Version version, string marker)
    {
        using var assembly = AssemblyDefinition.CreateAssembly(new AssemblyNameDefinition(name, version), name, ModuleKind.Dll);
        assembly.MainModule.Types.Add(new TypeDefinition("Fixture", marker, TypeAttributes.Public | TypeAttributes.Class, assembly.MainModule.TypeSystem.Object));
        using var image = new MemoryStream();
        assembly.Write(image);
        return image.ToArray();
    }

    private static void WithDirectory(Action<string> action)
    {
        var directory = Path.Combine(Path.GetTempPath(), "raven-assembly-resolver-" + Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(directory);
        try { action(directory); }
        finally { Directory.Delete(directory, recursive: true); }
    }
}
