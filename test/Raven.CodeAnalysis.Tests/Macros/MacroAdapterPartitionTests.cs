using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "DotNet")]
public sealed class MacroAdapterPartitionTests
{
    [Fact]
    public void ConstructorInjectedExecutorRemainsInRuntimeAssemblyWithInternalDependencies()
    {
        var tree = SyntaxTree.ParseText("""
            import Raven.CodeAnalysis.Macros.*
            internal class Helper {
                static func Read(value: int) -> int => value
            }
            internal class Adapter : IMacroExecutor {
                private val _value: int
                init(value: int) { _value = value }
                val ApplicationKind: MacroApplicationKind => MacroApplicationKind.Freestanding
                func Expand(context: MacroExecutionContext) -> MacroExecutionResult =>
                    MacroExecutionResult.Freestanding(FreestandingMacroExpansionResult.Empty)
                func Read() -> int => Helper.Read(_value)
            }
            class Probe {
                static func Read() -> int => Adapter(42).Read()
            }
            """);
        var compilation = Compilation.Create("RuntimeMacroAdapter", [],
                [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(Compilation).Assembly.Location)],
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTreesWithLocalMacros(tree);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.True(loaded.Assembly.GetType("Adapter")!.IsNotPublic);
        Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Read")!.Invoke(null, null));
    }
}
