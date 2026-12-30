using System.Reflection;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Targets;

using CSAnalysis = Microsoft.CodeAnalysis;
using CSharp = Microsoft.CodeAnalysis.CSharp;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class SharedFrameworkIsolationTests
{
    [Theory]
    [InlineData(100, 101)]
    [InlineData(101, 100)]
    public void DotNet_ImageMacroCanUseTheRequestedFrameworkAfterAnotherVersionLoads(int first, int second)
    {
        var root = Directory.CreateTempSubdirectory("raven-macro-framework-");
        try
        {
            var name = "Microsoft.AspNetCore.Example" + Guid.NewGuid().ToString("N");
            var earlier = Load(root.FullName, name, first);
            var later = Load(root.FullName, name, second);
            var image = Path.Combine(root.FullName, "Provider.dll");
            Emit(image, 1, "public class Helper : Api { }",
                CSAnalysis.MetadataReference.CreateFromImage(File.ReadAllBytes(earlier.Assembly.Location)),
                CSAnalysis.MetadataReference.CreateFromImage(File.ReadAllBytes(earlier.BaseType!.Assembly.Location)));

            // Discovery must load the helper's base type even though the image exports no macros.
            var reference = MacroReference.CreateFromImage(File.ReadAllBytes(image));
            Assert.Empty(reference.Macros);
            Assert.Same(earlier.Assembly, DotNetHostRuntime.FindLoadedFrameworkAssembly(earlier.Assembly.GetName()));
            Assert.Same(later.Assembly, DotNetHostRuntime.FindLoadedFrameworkAssembly(later.Assembly.GetName()));
            Assert.Null(DotNetHostRuntime.FindLoadedFrameworkAssembly(new AssemblyName(name)));
            Assert.Null(DotNetHostRuntime.FindLoadedFrameworkAssembly(new AssemblyName(name) { Version = new Version(102, 0, 0, 0) }));
        }
        finally
        {
            DeleteFramework(root);
        }
    }

    [Theory]
    [InlineData(100, 101)]
    [InlineData(101, 100)]
    public void DotNet_SharedFrameworkDependenciesFollowTheSelectedPack(int first, int second)
    {
        var root = Directory.CreateTempSubdirectory("raven-framework-");
        try
        {
            var name = "Api" + Guid.NewGuid().ToString("N");
            var earlier = Load(root.FullName, name, first);
            var later = Load(root.FullName, name, second);

            Assert.Null(DotNetHostRuntime.FindLoadedAssembly([earlier.Assembly, later.Assembly], name));
            Assert.Equal(first, earlier.Assembly.GetName().Version!.Major);
            Assert.Equal(first, earlier.BaseType!.Assembly.GetName().Version!.Major);
            Assert.Equal(second, later.Assembly.GetName().Version!.Major);
            Assert.Equal(second, later.BaseType!.Assembly.GetName().Version!.Major);
        }
        finally
        {
            DeleteFramework(root);
        }
    }

    private static void DeleteFramework(DirectoryInfo root)
    {
        try
        {
            root.Delete(recursive: true);
        }
        catch (IOException) when (OperatingSystem.IsWindows())
        {
            // Loaded framework images can remain mapped until the test host exits.
        }
    }

    private static Type Load(string root, string name, int major)
    {
        var version = $"{major}.0.0";
        var pack = Directory.CreateDirectory(Path.Combine(root, "packs", "Microsoft.AspNetCore.App.Ref", version, "ref", $"net{major}.0"));
        var runtime = Directory.CreateDirectory(Path.Combine(root, "shared", "Microsoft.AspNetCore.App", version));
        var dependency = Path.Combine(runtime.FullName, name + ".Base.dll");
        var implementation = Path.Combine(runtime.FullName, name + ".dll");
        var reference = Path.Combine(pack.FullName, name + ".dll");
        Emit(dependency, major, "public class Base { }");
        Emit(implementation, major, "public class Api : Base { }", CSAnalysis.MetadataReference.CreateFromImage(File.ReadAllBytes(dependency)));
        File.Copy(implementation, reference);

        using var metadata = new MetadataLoadContext(
            new PathAssemblyResolver([typeof(object).Assembly.Location, reference]),
            typeof(object).Assembly.GetName().Name);
        var host = new DotNetHostRuntime();
        var assembly = host.RegisterRuntimeAssembly(metadata.LoadFromAssemblyPath(reference), reference);
        Assert.NotNull(assembly);
        return assembly.GetType("Api", throwOnError: true)!;
    }

    private static void Emit(string path, int major, string source, params CSAnalysis.MetadataReference[] references)
    {
        var compilation = CSharp.CSharpCompilation.Create(
            Path.GetFileNameWithoutExtension(path),
            [CSharp.CSharpSyntaxTree.ParseText($"[assembly: System.Reflection.AssemblyVersion(\"{major}.0.0.0\")] {source}")],
            [CSAnalysis.MetadataReference.CreateFromFile(typeof(object).Assembly.Location), .. references],
            new CSharp.CSharpCompilationOptions(CSAnalysis.OutputKind.DynamicallyLinkedLibrary));
        using var output = File.Create(path);
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
    }
}
