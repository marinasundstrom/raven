using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DecimalConstantMetadataTests
{
    [Fact]
    public void DotNetDecimalConstantsPreserveBitsAcrossReflectionAndImport()
    {
        var directory = Directory.CreateTempSubdirectory("raven-decimal-");
        try
        {
            var name = $"DecimalContract_{Guid.NewGuid():N}";
            var path = Path.Combine(directory.FullName, name + ".dll");
            var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
            var references = TestMetadataReferences.Default;
            var library = Compilation.Create(name, [SyntaxTree.ParseText("""
                public class Prices {
                    public const Amount: decimal = -12.3400m
                    public const Large: decimal = 79228162514264337593543950335m
                    public static func Read() -> decimal => Amount
                    public static func Default(amount: decimal = 1.2300m) -> decimal => amount
                }
                """)], references, options);
            using (var stream = File.Create(path))
            {
                var result = library.Emit(stream);
                Assert.True(result.Success, string.Join("\n", result.Diagnostics));
            }

            using var image = new MemoryStream(File.ReadAllBytes(path));
            using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
            var prices = loaded.Assembly.GetType("Prices")!;
            var amount = prices.GetField("Amount")!;
            Assert.True(amount.IsStatic && amount.IsInitOnly && !amount.IsLiteral);
            AssertBits(-12.3400m, amount.GetCustomAttribute<DecimalConstantAttribute>()!.Value);
            AssertBits(-12.3400m, amount.GetValue(null));
            AssertBits(decimal.MaxValue, prices.GetField("Large")!.GetValue(null));
            AssertBits(-12.3400m, prices.GetMethod("Read")!.Invoke(null, null));
            var parameter = Assert.Single(prices.GetMethod("Default")!.GetParameters());
            Assert.True(parameter.IsOptional);
            AssertBits(1.2300m, parameter.DefaultValue);

            var imports = references.Append(MetadataReference.CreateFromFile(path)).ToArray();
            var consumer = Compilation.Create("Consumer", [SyntaxTree.ParseText("""
                public class Copy {
                    public const Amount: decimal = Prices.Amount
                    public static func Read() -> decimal => Prices.Amount
                    public static func Default() -> decimal => Prices.Default()
                }
                """)], imports, options);
            using var output = new MemoryStream();
            var emitted = consumer.Emit(output);
            Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
            using var copy = TestAssemblyLoader.LoadFromStream(output, imports);
            var type = copy.Assembly.GetType("Copy")!;
            AssertBits(-12.3400m, type.GetField("Amount")!.GetValue(null));
            AssertBits(-12.3400m, type.GetMethod("Read")!.Invoke(null, null));
            AssertBits(1.2300m, type.GetMethod("Default")!.Invoke(null, null));
        }
        finally
        {
            directory.Delete(recursive: true);
        }
    }

    private static void AssertBits(decimal expected, object? actual)
        => Assert.Equal(decimal.GetBits(expected), decimal.GetBits(Assert.IsType<decimal>(actual)));
}
