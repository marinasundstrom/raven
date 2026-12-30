using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class StructuredDisplayMarkerTests
{
    [Theory]
    [InlineData("interface", true)]
    [InlineData("class", false)]
    public void DotNet_SourceMarkerOnlyAppliesWhenItIsAnInterface(string kind, bool expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            namespace Raven.Runtime.CompilerServices {
                public {{kind}} IRavenStructuredDisplay {}
            }

            namespace Example {
                public record Reading(Value: int)
                public union State {
                    case Ready
                    case Waiting
                }
            }
            """);
        var compilation = Compilation.Create("source-marker", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var marker = loaded.Assembly.GetType("Raven.Runtime.CompilerServices.IRavenStructuredDisplay", true)!;
        Assert.Equal(expected, marker.IsInterface);
        foreach (var name in new[] { "Example.Reading", "Example.State", "Example.State+Ready" })
        {
            var type = loaded.Assembly.GetType(name, true)!;
            Assert.Equal(expected, type.GetInterfaces().Contains(marker));
        }
    }
}
