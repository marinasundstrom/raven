using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class ArrayLengthEmissionTests(ITestOutputHelper output)
{
    [Fact]
    public void SystemArrayLengthAcceptsRectangularAndNonVectorArrays()
    {
        var tree = SyntaxTree.ParseText("""
            public class Array {
                public val Length: int => 17
                public func Read() -> int => Length
            }
            public class Reader {
                public static func Count(values: System.Array) -> int => values.Length
            }
            """);
        var compilation = Compilation.Create("ArrayLength", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            var assembly = System.Reflection.Assembly.Load(File.ReadAllBytes(path));
            var userArray = assembly.GetType("Array")!;
            Assert.Equal(17, userArray.GetMethod("Read")!.Invoke(Activator.CreateInstance(userArray), null));
            var reader = assembly.GetType("Reader")!;
            var count = reader.GetMethod("Count")!.CreateDelegate<Func<Array, int>>();
            Assert.Equal(6, count(new int[2, 3]));
            Assert.Equal(4, count(Array.CreateInstance(typeof(int), [4], [1])));
            if (IlVerifyTestHelper.TryResolve(output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation));
        }
        finally
        {
            File.Delete(path);
        }
    }
}
