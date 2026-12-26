using Mono.Cecil;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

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
