using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NullBlockResultExecutionTests(ITestOutputHelper output)
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void NullBlockResultPreservesCleanupAndVerifiesWhenToolAvailable(bool localFunction, bool interfaceResult)
    {
        var returnType = interfaceResult ? "IDisposable?" : "string?";
        var alternative = interfaceResult ? "System.IO.MemoryStream()" : "\"text\"";
        var expression = $$"""
            (if flag {
                use resource = Tracker()
                Tracker.Events += "body;"
                null
            } else { {{alternative}} })
            """;
        var body = localFunction
            ? $"func Local() -> {returnType} => {expression}\nreturn Local()"
            : $"return {expression}";
        var source = $$"""
            import System.*
            class Tracker : IDisposable {
                static var Events: string = ""
                init() { Events += "open;" }
                func Dispose() -> unit { Events += "dispose;" }
            }
            class Probe {
                static func Run(flag: bool) -> {{returnType}} {
                    {{body}}
                }
            }
            """;
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
            .Select(path => MetadataReference.CreateFromFile(path)).ToArray();
        var compilation = Compilation.Create("NullBlock" + Guid.NewGuid().ToString("N"),
            [SyntaxTree.ParseText(source)], references, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var path = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N") + ".dll");
        try
        {
            using (var image = File.Create(path))
            {
                var result = compilation.Emit(image);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }
            using var stream = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
            var method = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
            Assert.Equal(interfaceResult ? typeof(IDisposable) : typeof(string), method.ReturnType);
            var events = loaded.Assembly.GetType("Tracker")!.GetProperty("Events")!;
            var value = method.Invoke(null, [false]);
            if (interfaceResult) Assert.IsAssignableFrom<IDisposable>(value).Dispose();
            else Assert.Equal("text", value);
            Assert.Equal("", events.GetValue(null));
            Assert.Null(method.Invoke(null, [true]));
            Assert.Equal("open;body;dispose;", events.GetValue(null));
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Null-valued block must preserve a valid reference result at the conditional merge.");
        }
        finally
        {
            File.Delete(path);
        }
    }
}
