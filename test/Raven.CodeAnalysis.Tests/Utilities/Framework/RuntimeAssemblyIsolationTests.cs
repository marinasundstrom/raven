using System.Reflection;

using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class RuntimeAssemblyIsolationTests
{
    [Fact]
    public void DotNet_PreviousRegistrationDoesNotSupplyUnreferencedRuntimeTypes()
    {
        var name = "Fixture" + Guid.NewGuid().ToString("N");
        var library = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create(name,
            [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText($$"""
                namespace {{name}} {
                    public sealed class Marker { }
                }
                namespace System.Runtime.CompilerServices {
                    public sealed class TopLevelAttribute : System.Attribute { }
                }
                """)],
            [Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = library.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(image.ToArray());
        var first = new DotNetHostRuntime();
        first.RegisterRuntimeAssembly(assembly);
        var marker = name + ".Marker";
        Assert.Same(assembly.GetType(marker, throwOnError: true), first.ResolveRuntimeType(marker));

        var later = new DotNetHostRuntime();
        _ = later.GetHostMetadataAssemblyPaths();
        Assert.Null(later.ResolveRuntimeType(marker));
        Assert.NotSame(assembly, later.ResolveRuntimeType("System.Runtime.CompilerServices.TopLevelAttribute")?.Assembly);

        later.RegisterRuntimeAssembly(assembly);
        Assert.Same(assembly.GetType(marker), later.ResolveRuntimeType(marker));
    }
}
