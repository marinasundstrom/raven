using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class GenericInterfaceMethodDispatchTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_ImportedOverloadsKeepTheirGenericArity(bool genericOwner)
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var library = Compilation.Create("ReaderContracts", [SyntaxTree.ParseText("""
            public interface Reader {
                func Read() -> int
                func Read<T>() -> int
            }
            public interface TypedReader<T> {
                func Read() -> int
                func Read<U>() -> int
            }
            """)], TestMetadataReferences.Default, options);
        using var contractImage = new MemoryStream();
        var emitted = library.Emit(contractImage);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));

        var contractName = genericOwner ? "TypedReader<int>" : "Reader";
        var consumer = Compilation.Create("ReaderImplementation", [SyntaxTree.ParseText($$"""
            public class Provider : {{contractName}} {
                func Read() -> int => 40
                func Read<V>() -> int => 2
            }
            """)], [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(contractImage.ToArray())], options);
        using var image = new MemoryStream();
        var result = consumer.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(contractImage, library.References);
        var context = System.Runtime.Loader.AssemblyLoadContext.GetLoadContext(loaded.Assembly)!;
        image.Position = 0;
        var provider = context.LoadFromStream(image).GetType("Provider", throwOnError: true)!;
        var instance = Activator.CreateInstance(provider);
        var contract = Assert.Single(provider.GetInterfaces());
        var methods = contract.GetMethods();
        var ordinary = Assert.Single(methods, method => !method.IsGenericMethod);
        var generic = Assert.Single(methods, method => method.IsGenericMethodDefinition);
        Assert.Equal(40, ordinary.Invoke(instance, null));
        Assert.Equal(2, generic.MakeGenericMethod(typeof(string)).Invoke(instance, null));
    }

    [Theory]
    [InlineData(false, "T", "")]
    [InlineData(false, "U", "")]
    [InlineData(true, "T", "")]
    [InlineData(true, "U", "")]
    [InlineData(false, "U", "Root.")]
    [InlineData(true, "U", "Root.")]
    public void MethodTypeParametersMatchByPositionAcrossInterfaceOwners(bool inherited, string parameterName, string qualifier)
    {
        var source = $$"""
            public class Box<T>(val Value: T) { }
            public interface Root {
                func Read<T>(value: Box<T>) -> T
                func Read(value: int) -> int
            }
            public interface Derived : Root { }
            public class Reader : {{(inherited ? "Derived" : "Root")}} {
                func {{qualifier}}Read<{{parameterName}}>(value: Box<{{parameterName}}>) -> {{parameterName}} => value.Value
                func {{qualifier}}Read(value: int) -> int => value + 1
            }
            func Main() -> int {
                let reader: Root = Reader()
                return reader.Read<int>(Box<int>(40)) + reader.Read(1)
            }
            """;
        var compilation = Compilation.Create("GenericMethodDispatch" + Guid.NewGuid().ToString("N"),
            [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        Assert.Equal(42, assembly.EntryPoint!.Invoke(null, null));
        var map = assembly.GetType("Reader")!.GetInterfaceMap(assembly.GetType("Root")!);
        Assert.Equal(2, map.TargetMethods.Length);
        Assert.Single(map.TargetMethods.Where(method => method.IsGenericMethodDefinition));
    }

    [Fact]
    public void GenericArityDistinguishesOtherwiseIdenticalOverloads()
    {
        var tree = SyntaxTree.ParseText("""
            public interface Contract { func Read<T>() -> int }
            public class Reader : Contract {
                func Read() -> int => 0
                func Read<U>() -> int => 42
            }
            func Main() -> int {
                let reader: Contract = Reader()
                return reader.Read<int>()
            }
            """);
        var compilation = Compilation.Create("GenericArityDispatch", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        Assert.Equal(42, Assembly.Load(image.ToArray()).EntryPoint!.Invoke(null, null));
    }

}
