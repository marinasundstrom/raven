using System.Runtime.Loader;

using Mono.Cecil;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

// Runtime compilation discovers loaded assembly paths process-wide. The fixture
// must not disappear between another test's reference discovery and metadata load.
[CollectionDefinition("Temporary array assembly", DisableParallelization = true)]
public sealed class TemporaryArrayAssemblyCollection { }

[Collection("Temporary array assembly")]
[Trait("Target", "DotNet")]
public sealed class NonVectorArrayTests : IDisposable
{
    private readonly string _fixturePath = Path.Combine(Path.GetTempPath(), $"ArrayFixture-{Guid.NewGuid():N}.dll");

    public void Dispose() => File.Delete(_fixturePath);

    [Theory]
    [InlineData("return Storage.Values[^1]")]
    [InlineData("return Storage.Values[0..1].Length")]
    [InlineData("Storage.Values[^1] = 3\nreturn 0")]
    [InlineData("let i = ^1\nreturn Storage.Values[i]")]
    public void VectorOnlyIndicesAreRejected(string body)
    {
        var compilation = CreateCompilation(CreateFixture(), body);

        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0021", error.Id);
        Assert.Contains("int[*]", error.GetMessage());
    }

    [Fact]
    public void ImportedArrayUsesItsActualLowerBound()
    {
        var fixture = CreateFixture();
        var compilation = CreateCompilation(fixture, """
            Storage.Values[5] = Storage.Values[6] + 3
            return Storage.Values[5]
            """);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var context = new AssemblyLoadContext(nameof(NonVectorArrayTests), isCollectible: true);
        try
        {
            using var input = new MemoryStream(fixture);
            var storage = context.LoadFromStream(input).GetType("Fixtures.Storage")!;
            var values = Array.CreateInstance(typeof(int), [2], [5]);
            values.SetValue(42, 6);
            storage.GetField("Values")!.SetValue(null, values);

            image.Position = 0;
            var consumer = context.LoadFromStream(image).GetType("ArrayConsumer")!;
            Assert.Equal(45, consumer.GetMethod("Run")!.Invoke(null, null));
            Assert.Equal(45, values.GetValue(5));
        }
        finally
        {
            context.Unload();
        }
    }

    private static byte[] CreateFixture()
    {
        using var assembly = AssemblyDefinition.CreateAssembly(
            new AssemblyNameDefinition("ArrayFixture", new Version(1, 0)), "ArrayFixture", ModuleKind.Dll);
        var module = assembly.MainModule;
        var owner = new TypeDefinition("Fixtures", "Storage",
            TypeAttributes.Public | TypeAttributes.Abstract | TypeAttributes.Sealed, module.ImportReference(typeof(object)));
        module.Types.Add(owner);
        var array = new ArrayType(module.ImportReference(typeof(int)));
        array.Dimensions[0] = new ArrayDimension(0, null);
        owner.Fields.Add(new FieldDefinition("Values", FieldAttributes.Public | FieldAttributes.Static, array));
        using var stream = new MemoryStream();
        assembly.Write(stream);
        return stream.ToArray();
    }

    private Compilation CreateCompilation(byte[] fixture, string body)
    {
        var tree = SyntaxTree.ParseText($$"""
            import Fixtures.*

            class ArrayConsumer {
                static func Run() -> int {
                    {{body}}
                }
            }
            """);
        return Compilation.Create("ArrayConsumer", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location), MetadataReference.CreateFromImage(fixture, _fixturePath)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
    }
}
