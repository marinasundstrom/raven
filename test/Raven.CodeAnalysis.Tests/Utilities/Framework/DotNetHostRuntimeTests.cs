using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class DotNetHostRuntimeTests
{
    [Theory]
    [InlineData(nameof(Compilation.CoreAssembly))]
    [InlineData(nameof(Compilation.RuntimeCoreAssembly))]
    [InlineData(nameof(Compilation.EmitCoreAssembly))]
    public void DotNetCoreAssemblyQueriesInitializeFreshSnapshots(string query)
    {
        var compilation = Compilation.Create("Core", [], TestMetadataReferences.Default, CompilationOptions.DotNet);
        var first = query switch
        {
            nameof(Compilation.CoreAssembly) => compilation.CoreAssembly,
            nameof(Compilation.RuntimeCoreAssembly) => compilation.RuntimeCoreAssembly,
            _ => compilation.EmitCoreAssembly
        };

        Assert.NotNull(first);
        Assert.True(compilation.IsSetupComplete);
        Assert.Same(typeof(object).Assembly, compilation.RuntimeCoreAssembly);
        Assert.NotSame(compilation.RuntimeCoreAssembly, compilation.CoreAssembly);
    }

    [Fact]
    public void CompilationHostAccessInitializesMetadataAndRemainsSnapshotLocal()
    {
        var compilation = Compilation.Create("HostAccess", syntaxTrees: [],
            references: TestMetadataReferences.Default, options: CompilationOptions.DotNet);

        var host = compilation.DotNetHostRuntime;

        Assert.NotNull(compilation.CoreAssembly);
        Assert.NotSame(typeof(object).Assembly, compilation.CoreAssembly);
        Assert.Same(host, compilation.DotNetHostRuntime);
        var metadataType = compilation.CoreAssembly.GetType("System.String", throwOnError: true)!.GetTypeInfo();
        Assert.Same(typeof(string), host.ResolveRuntimeType(metadataType));
        var symbol = Assert.IsAssignableFrom<Raven.CodeAnalysis.Symbols.PENamedTypeSymbol>(
            compilation.GetSpecialType(SpecialType.System_String));
        Assert.Same(typeof(string), host.ResolveRuntimeType(symbol));

        var next = compilation.AddSyntaxTrees(Raven.CodeAnalysis.Syntax.SyntaxTree.ParseText("class Example { }"));
        Assert.NotSame(host, next.DotNetHostRuntime);
        Assert.Same(typeof(string), next.DotNetHostRuntime.ResolveRuntimeType("System.String"));
        Assert.Same(host, compilation.DotNetHostRuntime);
    }

}
