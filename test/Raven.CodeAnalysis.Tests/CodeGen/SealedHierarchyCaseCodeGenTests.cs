using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

public class SealedHierarchyCaseCodeGenTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_HoistedCasesKeepDistinctEnclosingTypes()
    {
        var tree = SyntaxTree.ParseText("""
            public class Left {
                public sealed interface Choice<T> {
                    public record Item(Value: int) : Choice<int>
                }
            }
            public class Right {
                public sealed interface Choice<T> {
                    public record Item(Value: int) : Choice<int>
                }
            }
            """);
        var compilation = Compilation.Create("NestedChoices", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        foreach (var owner in new[] { "Left", "Right" })
        {
            var root = loaded.Assembly.GetType(owner + "+Choice`1", throwOnError: true)!;
            var attribute = Assert.Single(root.GetCustomAttributesData(), a => a.AttributeType.Name == "ClosedHierarchyAttribute");
            var arguments = Assert.IsAssignableFrom<IEnumerable<System.Reflection.CustomAttributeTypedArgument>>(
                Assert.Single(attribute.ConstructorArguments).Value);
            var item = Assert.IsAssignableFrom<Type>(Assert.Single(arguments).Value);
            Assert.False(item.ContainsGenericParameters);
            Assert.True(root.MakeGenericType(typeof(int)).IsAssignableFrom(item));
        }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GenericCaseMemberCallsAndRecordFormattingUseEmittedArity(bool release)
    {
        var compilation = Compilation.Create("GenericCaseMembers", [SyntaxTree.ParseText("""
            public sealed interface Box<T> {
                func Read() -> T
                public record Item<T>(Value: T) : Box<T> {
                    func Read() -> T => Value
                }
            }
            public class Consumer {
                static func Read() -> int => Box.Item<int>(42).Read()
                static func Format() -> string => Box.Item<int>(42).ToString()
            }
            """)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
                .WithOptimizationLevel(release ? OptimizationLevel.Release : OptimizationLevel.Debug));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var consumer = loaded.Assembly.GetType("Consumer")!;
        Assert.Equal(42, consumer.GetMethod("Read")!.Invoke(null, null));
        Assert.Contains("42", (string)consumer.GetMethod("Format")!.Invoke(null, null)!);
    }
}
