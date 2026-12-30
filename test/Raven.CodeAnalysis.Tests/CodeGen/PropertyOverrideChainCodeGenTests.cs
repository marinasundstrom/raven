using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class PropertyOverrideChainCodeGenTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void IntermediateSourceBasePreservesVirtualAndInterfaceDispatch(bool reverseTrees)
    {
        string[] sources =
        [
            """
            interface Symbol { val IsStatic: bool { get; } }
            interface MethodSymbol : Symbol { }
            interface Entry : MethodSymbol { }
            abstract class Root : Symbol { virtual val IsStatic: bool => false }
            abstract class Source : Root { }
            """,
            """
            open partial class Method : Source, MethodSymbol {
                private field _isStatic: bool = false
                override val IsStatic: bool => _isStatic
            }
            """,
            """
            partial class Leaf : Method, Entry { override val IsStatic: bool => true }
            class Probe {
                static func Run() -> bool {
                    let leaf = Leaf()
                    let root: Root = leaf
                    let method: Method = leaf
                    let symbol: Symbol = leaf
                    let entry: Entry = leaf
                    return root.IsStatic && method.IsStatic && symbol.IsStatic && entry.IsStatic
                }
            }
            """
        ];
        var trees = sources.Select(source => SyntaxTree.ParseText(source)).ToArray();
        var compilation = Compilation.Create("PropertyOverrideDispatch", reverseTrees ? trees.Reverse().ToArray() : trees,
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
