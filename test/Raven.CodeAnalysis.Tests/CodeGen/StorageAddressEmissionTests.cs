using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class StorageAddressEmissionTests
{
    [Theory]
    [InlineData("System.Span")]
    [InlineData("System.ReadOnlySpan")]
    public void StackAllocProjectsSpanConstructorForSourceStruct(string span)
    {
        Assert.Equal(42, Run($$"""
            struct Cell {
                public field Value: int = 0
            }

            class Probe {
                static func Run() -> int {
                    let cells: {{span}}<Cell> = stackalloc Cell[42]
                    return cells.Length
                }
            }
            """));
    }

    [Theory]
    [InlineData("First() + (stackalloc int[Count()]).Length")]
    [InlineData("Sum(First(), stackalloc int[Count()])")]
    public void StackAllocEvaluatesArgumentsOnceInOrder(string expression)
    {
        Assert.Equal(1242, Run($$"""
            class Probe {
                private static var trace: int = 0

                static func First() -> int {
                    trace = trace * 10 + 1
                    return 40
                }

                static func Count() -> int {
                    trace = trace * 10 + 2
                    return 2
                }

                static func Sum(x: int, values: System.Span<int>) -> int => x + values.Length

                static func Run() -> int {
                    let result = {{expression}}
                    return trace * 100 + result
                }
            }
            """));
    }

    [Fact]
    public void AddressOfNestedFieldWritesThroughToArrayStorage()
    {
        Assert.Equal(42, Run("""
            struct Cell {
                public field Value: int = 0
            }

            class Probe {
                unsafe static func Run() -> int {
                    let cells: Cell[] = [Cell()]
                    let pointer: *int = &cells[0].Value
                    *pointer = 42
                    return cells[0].Value
                }
            }
            """));
    }

    private static object? Run(string source)
    {
        var compilation = Compilation.Create("StorageAddresses", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        return loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, null);
    }
}
