using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

// This checks the C# project's build output. Reader behavior is shared separately.
public sealed class CompilerXmlDocumentationTests
{
    [Fact]
    public void MetadataReferences_LoadSidecarXmlDocumentation_ForRavenCodeAnalysis()
    {
        var ravenCodeAnalysisPath = typeof(Compilation).Assembly.Location;
        Assert.True(File.Exists(ravenCodeAnalysisPath), $"Expected Raven.CodeAnalysis assembly at '{ravenCodeAnalysisPath}'.");
        Assert.True(
            File.Exists(Path.ChangeExtension(ravenCodeAnalysisPath, ".xml")),
            $"Expected XML documentation next to '{ravenCodeAnalysisPath}'.");

        var compilation = Compilation.Create(
            "consumer",
            syntaxTrees: [],
            references: [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(ravenCodeAnalysisPath)],
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var syntaxFactory = compilation.GetTypeByMetadataName("Raven.CodeAnalysis.Syntax.SyntaxFactory");
        Assert.NotNull(syntaxFactory);

        var storedPropertyDeclaration = syntaxFactory!
            .GetMembers("StoredPropertyDeclaration")
            .OfType<MethodSymbol>()
            .Single();

        var documentation = storedPropertyDeclaration.GetDocumentationComment();
        Assert.NotNull(documentation);
        Assert.Equal(Raven.CodeAnalysis.DocumentationFormat.Xml, documentation!.Format);
        Assert.Contains("stored property", documentation!.Content, StringComparison.OrdinalIgnoreCase);
        Assert.Contains("PropertyDeclaration", documentation.Content, StringComparison.Ordinal);
    }
}
