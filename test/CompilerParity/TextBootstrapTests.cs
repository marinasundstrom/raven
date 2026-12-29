using System.Runtime.Loader;
using System.Text;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CompilerParity.Tests;

[Trait("Target", "DotNet")]
public sealed class TextBootstrapTests
{
    [Fact]
    public void DotNet_CompilesAndRunsTextSourcesWithOnlyFrameworkReferences()
    {
        const string prefix = "Bootstrap.Text.";
        var assembly = typeof(TextBootstrapTests).Assembly;
        var trees = assembly.GetManifestResourceNames()
            .Where(name => name.StartsWith(prefix, StringComparison.Ordinal))
            .Order(StringComparer.Ordinal)
            .Select(name =>
            {
                using var reader = new StreamReader(assembly.GetManifestResourceStream(name)!);
                return SyntaxTree.ParseText(reader.ReadToEnd(), path: name[prefix.Length..]);
            }).ToArray();
        Assert.NotEmpty(trees);

        var framework = TargetFrameworkResolver.ResolveVersion("net11.0");
        var references = TargetFrameworkResolver.GetReferenceAssemblies(framework)
            .Select(MetadataReference.CreateFromFile).ToArray();
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithFrameworkProjectionMode(FrameworkProjectionMode.None)
            .WithEmbedCoreTypes(true);
        var compilation = Compilation.Create("Bootstrap.Text", trees, references, options);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var context = new AssemblyLoadContext("Bootstrap.Text", isCollectible: true);
        try
        {
            image.Position = 0;
            var library = context.LoadFromStream(image);
            Assert.DoesNotContain(library.GetReferencedAssemblies(),
                reference => reference.Name is "Raven.CodeAnalysis" or "Raven.CodeAnalysis.Raven");
            var type = library.GetType("Raven.CodeAnalysis.Text.SourceText", throwOnError: true)!;
            var from = type.GetMethod("From", [typeof(string), typeof(Encoding)])!;
            var text = from.Invoke(null, ["first\r\nsecond\nthird", null]);
            Assert.Equal(3, type.GetMethod("GetLineCount")!.Invoke(text, null));
        }
        finally
        {
            context.Unload();
        }
    }
}
