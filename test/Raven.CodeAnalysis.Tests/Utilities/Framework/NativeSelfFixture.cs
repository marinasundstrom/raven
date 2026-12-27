using Mono.Cecil;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

internal static class NativeSelfFixture
{
    internal static CompilationOptions SelfOptions() => CompilationOptions.NeoCLR
        .WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
        .WithRuntimeTypeOfContract(null)
        .WithRuntimeSelfTypeContract(new("NativeSelfReference", "NativeSelfMarker"));

    internal static MetadataReference[] References()
    {
        var marker = Compilation.Create("NativeSelfReference", [SyntaxTree.ParseText("public sealed class NativeSelfMarker {}")],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        Assert.True(marker.Emit(image).Success);
        // A synthetic CLI core keeps these compiler/metadata tests independent of
        // external neoCLR bundles. Native execution is verified in the runtime repo.
        var corePath = TestMetadataReferences.Default.OfType<PortableExecutableReference>()
            .Single(reference => Path.GetFileName(reference.FilePath) == "System.Runtime.dll").FilePath!;
        using var core = AssemblyDefinition.ReadAssembly(corePath);
        core.Name.Name = "NeoCLR.CoreProbe";
        core.Name.PublicKey = [];
        using var coreImage = new MemoryStream();
        core.Write(coreImage);
        return [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(coreImage.ToArray()),
            MetadataReference.CreateFromImage(image.ToArray())];
    }
}
