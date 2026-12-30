using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class DeconstructionTargetTests
{
    [Fact]
    public void ImportedValueTuplePopulatesDeclarationLocals()
    {
        Assert.Equal("42:stored", Run("""
            public class Runner {
                static func Run() -> string {
                    let (number, text) = System.ValueTuple.Create(42, "stored")
                    return "${number}:${text}"
                }
            }
            """));
    }

    [Theory]
    [InlineData("first, second")]
    [InlineData("self.first, self.second")]
    public void ConstructorInitializesReadonlyFields(string targets)
    {
        Assert.Equal(12, Run($$"""
            class Pair {
                private readonly field first: int
                private readonly field second: int
                init() { ({{targets}}) = (1, 2) }
                func Read() -> int => first * 10 + second
            }
            public class Runner {
                static func Run() -> int => Pair().Read()
            }
            """));
    }

    [Fact]
    public void ArrayLocationIsCapturedBeforeLocalStores()
    {
        Assert.Equal("1:42:0", Run("""
            public class Runner {
                static func Run() -> string {
                    let items: int[] = [0, 0]
                    var index = 0
                    (index, items[index]) = (1, 42)
                    return "${index}:${items[0]}:${items[1]}"
                }
            }
            """));
    }

    [Fact]
    public void ReceiversPrecedeRightSideAndSettersFollowIt()
    {
        Assert.Equal("ABRSS:2", Run("""
            class Box {
                private field stored: int = 0
                var Value: int {
                    get => stored
                    set { Runner.Trace += "S"; stored = value }
                }
            }
            public class Runner {
                static field Trace: string = ""
                private static readonly field box: Box = Box()
                private static func Get(label: string) -> Box { Trace += label; return box }
                private static func Values() -> (int, int) { Trace += "R"; return (1, 2) }
                static func Run() -> string {
                    (Get("A").Value, Get("B").Value) = Values()
                    return "${Trace}:${box.Value}"
                }
            }
            """));
    }

    [Fact]
    public void ConversionsRunOnceBeforeAnySetter()
    {
        Assert.Equal("12AB", Run("""
            class Item(val Id: int) {
                static func implicit(item: Item) -> int {
                    Runner.Trace += item.Id.ToString()
                    return item.Id
                }
            }
            public class Runner {
                static field Trace: string = ""
                private static var First: int {
                    get => 0
                    set { Trace += "A" }
                }
                private static var Second: int {
                    get => 0
                    set { Trace += "B" }
                }
                static func Run() -> string {
                    (First, Second) = (Item(1), Item(2))
                    return Trace
                }
            }
            """));
    }

    [Fact]
    public void NestedTargetsAndFieldSwapUseOriginalValues()
    {
        Assert.Equal(213, Run("""
            public class Runner {
                private field first: int = 0
                private field second: int = 0
                private field third: int = 0
                private func Execute() -> int {
                    (self.first, (self.second, self.third)) = (1, (2, 3))
                    (first, second) = (second, first)
                    return first * 100 + second * 10 + third
                }
                static func Run() -> int => Runner().Execute()
            }
            """));
    }

    [Fact]
    public void AppliesNullableAndNumericConversions()
    {
        Assert.Equal("null:42", Run("""
            public class Runner {
                static func Run() -> string {
                    var text: string? = "before"
                    var number: long = 0
                    (text, number) = (null, 42)
                    return "${text ?? "null"}:${number}"
                }
            }
            """));
    }

    private static object? Run(string source)
    {
        var compilation = Compilation.Create("DeconstructionTargets", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        return loaded.Assembly.GetType("Runner")!.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!.Invoke(null, null);
    }
}
