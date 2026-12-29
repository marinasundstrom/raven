using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[CollectionDefinition(nameof(BinderTreePrinterTests), DisableParallelization = true)]
public sealed class BinderTreePrinterCollection;

[Collection(nameof(BinderTreePrinterTests))]
[Trait("Target", "Shared")]
public sealed class BinderTreePrinterTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void PrintsNestedScopesAndSyntaxWithOptionalColor(bool colorize)
    {
        var tree = SyntaxTree.ParseText("""
            namespace Example {
                class Store {
                    func Read() -> int {
                        return 42
                    }
                }
            }
            """);
        var compilation = Compilation.Create("binder-tree", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var original = Console.Out;
        var originalColor = BinderTreePrinter.Colorize;
        using var output = new StringWriter();
        try
        {
            Console.SetOut(output);
            model.PrintBinderTree(colorize);
        }
        finally
        {
            Console.SetOut(original);
            BinderTreePrinter.Colorize = originalColor;
        }

        var text = output.ToString();
        Assert.Equal(colorize, text.Contains("\u001b[", StringComparison.Ordinal));
        Assert.Contains("GlobalBinder", text);
        Assert.Contains("NamespaceBinder", text);
        Assert.Contains("TypeDeclarationBinder", text);
        Assert.Contains("Store", text);
        Assert.Contains("Read", text);
        Assert.Contains("MethodDeclaration", text);
        Assert.Contains("└── ", text);
    }
}
