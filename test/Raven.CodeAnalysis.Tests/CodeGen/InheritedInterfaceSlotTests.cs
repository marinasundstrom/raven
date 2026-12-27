using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class InheritedInterfaceSlotTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_ConstructedBaseSuppliesBothInterfaceSlots(bool imported)
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var storage = SyntaxTree.ParseText("""
            public abstract class Storage<T> {
                func Echo(value: T) -> T => value
                func Echo(value: string) -> string => value
            }
            """);
        var contracts = SyntaxTree.ParseText("""
            public interface First {
                func Echo(value: int) -> int
            }
            public interface Second {
                func Echo(value: int) -> int
            }
            public class Consumer : Storage<int>, First, Second { }
            """);
        var library = Compilation.Create("GenericStorage", [storage], TestMetadataReferences.Default, options);
        using var libraryImage = new MemoryStream();
        var emitted = library.Emit(libraryImage);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));

        var consumer = Compilation.Create("GenericSlotConsumer", imported ? [contracts] : [storage, contracts],
            imported ? [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(libraryImage.ToArray())]
                     : TestMetadataReferences.Default, options);
        using var image = new MemoryStream();
        var result = consumer.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(libraryImage, library.References);
        var context = System.Runtime.Loader.AssemblyLoadContext.GetLoadContext(loaded.Assembly)!;
        image.Position = 0;
        var assembly = context.LoadFromStream(image);
        var derived = assembly.GetType("Consumer", throwOnError: true)!;
        var instance = Activator.CreateInstance(derived);
        Assert.False(derived.BaseType!.GetMethod("Echo", [typeof(string)])!.IsVirtual);
        foreach (var name in new[] { "First", "Second" })
        {
            var contract = assembly.GetType(name, throwOnError: true)!;
            Assert.Equal(42, contract.GetMethod("Echo")!.Invoke(instance, [42]));
            var target = Assert.Single(derived.GetInterfaceMap(contract).TargetMethods);
            Assert.Equal(imported ? derived : derived.BaseType, target.DeclaringType);
        }
    }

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

    [Fact]
    public void DotNet_DerivedClassForwardsImportedNonvirtualMembers()
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var library = Compilation.Create("SlotLibrary", [SyntaxTree.ParseText("""
            public abstract class Storage {
                val Left: int => 40
                func Add(right: int) -> int => Left + right
                func Add(right: string) -> string => right
                func Identity<T>(value: T) -> T => value
            }
            """)], TestMetadataReferences.Default, options);
        using var libraryImage = new MemoryStream();
        var emitted = library.Emit(libraryImage);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));

        var consumer = Compilation.Create("SlotConsumer", [SyntaxTree.ParseText("""
            public interface Pair {
                val Left: int { get; }
                func Add(right: int) -> int
                func Identity<U>(value: U) -> U
            }
            public interface DerivedPair : Pair { }
            public class Sum : Storage, DerivedPair { }
            """)], [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(libraryImage.ToArray())], options);
        using var image = new MemoryStream();
        var result = consumer.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(libraryImage, library.References);
        var context = System.Runtime.Loader.AssemblyLoadContext.GetLoadContext(loaded.Assembly)!;
        image.Position = 0;
        var assembly = context.LoadFromStream(image);
        var contract = assembly.GetType("Pair")!;
        var derived = assembly.GetType("Sum", throwOnError: true)!;
        var instance = Activator.CreateInstance(derived);
        Assert.False(derived.BaseType!.GetMethod("Add", [typeof(int)])!.IsVirtual);
        Assert.Equal(40, contract.GetProperty("Left")!.GetValue(instance));
        Assert.Equal(42, contract.GetMethod("Add")!.Invoke(instance, [2]));
        Assert.Equal("ok", contract.GetMethod("Identity")!.MakeGenericMethod(typeof(string)).Invoke(instance, ["ok"]));
        Assert.Empty(derived.GetMethods(System.Reflection.BindingFlags.DeclaredOnly |
            System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.Public));
    }
}
