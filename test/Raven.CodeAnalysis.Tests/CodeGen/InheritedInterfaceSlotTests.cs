using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class InheritedInterfaceSlotTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_DerivedClassUsesInheritedPublicMembers(bool derivedFirst)
    {
        var contracts = SyntaxTree.ParseText("""
            public interface Pair {
                val Left: int { get; }
                func Add(right: int) -> int
            }
            public interface DerivedPair : Pair { }
            """);
        var parent = SyntaxTree.ParseText("""
            public abstract class Storage {
                val Left: int => 40
                func Add(right: int) -> int => Left + right
                func Add(right: string) -> string => right
            }
            """);
        var child = SyntaxTree.ParseText("public class Sum : Storage, DerivedPair { }");
        var compilation = Compilation.Create("InheritedSlots",
            derivedFirst ? [contracts, child, parent] : [contracts, parent, child],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var contract = loaded.Assembly.GetType("Pair")!;
        var derived = loaded.Assembly.GetType("Sum", throwOnError: true)!;
        var instance = Activator.CreateInstance(derived);
        Assert.Equal(40, contract.GetProperty("Left")!.GetValue(instance));
        Assert.Equal(42, contract.GetMethod("Add")!.Invoke(instance, [2]));
        Assert.False(derived.BaseType!.GetMethod("Add", [typeof(string)])!.IsVirtual);
    }
}
