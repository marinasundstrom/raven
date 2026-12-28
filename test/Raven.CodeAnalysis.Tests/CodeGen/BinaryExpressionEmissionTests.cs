using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class BinaryExpressionEmissionTests
{
    [Theory]
    [InlineData("Offset() + Address(p)", 42)]
    [InlineData("Address(p) + Offset()", 51)]
    public void PointerAdditionEvaluatesOperandsInSourceOrder(string expression, int expected)
    {
        Assert.Equal(expected, Run($$"""
            class Probe {
                private static var trace: int = 0

                static func Offset() -> int {
                    trace = trace * 10 + 1
                    return 0
                }

                unsafe static func Address(value: *int) -> *int {
                    trace = trace * 10 + 2
                    return value
                }

                unsafe static func Run() -> int {
                    var n = 30
                    let p: *int = &n
                    let result = {{expression}}
                    return trace + *result
                }
            }
            """));
    }

    [Theory]
    [InlineData("Read([...items])")]
    [InlineData("Read([for x in items => x])")]
    public void RightOperandCanEnumerateInsideProtectedRegion(string expression)
    {
        Assert.Equal(42, Run($$"""
            class Probe {
                static func Read(values: int[]) -> int => values[0]

                static func Run() -> int {
                    let items: System.Collections.Generic.IEnumerable<int> = [40]
                    return 2 + {{expression}}
                }
            }
            """));
    }

    [Theory]
    [InlineData("==", true, true, false)]
    [InlineData("!=", false, false, true)]
    [InlineData(">=", true, false, false)]
    [InlineData("<", false, false, false)]
    public void LiftedDecimalComparison(string op, bool equal, bool bothAbsent, bool oneAbsent)
    {
        Assert.Equal(new[] { equal, bothAbsent, oneAbsent, oneAbsent }, Run($$"""
            class Probe {
                static func Compare(a: decimal?, b: decimal?) -> bool => a {{op}} b

                static func Run() -> bool[] {
                    return [Compare(1.0m, 1.00m), Compare(null, null), Compare(1.0m, null), Compare(null, 1.0m)]
                }
            }
            """));
    }

    [Theory]
    [InlineData("==", "Number?", "Number?", 1)]
    [InlineData("!=", "Number?", "Number?", 2)]
    [InlineData("!=", "Number?", "Number", 2)]
    [InlineData("!=", "Number", "Number?", 2)]
    public void LiftedComparisonCallsTheSelectedOperator(string op, string left, string right, int expected)
    {
        Assert.Equal(expected, Run($$"""
            struct Number {
                static var Calls: int = 0

                static func ==(a: Number, b: Number) -> bool {
                    Calls = Calls * 10 + 1
                    return true
                }

                static func !=(a: Number, b: Number) -> bool {
                    Calls = Calls * 10 + 2
                    return false
                }
            }

            class Probe {
                static func Compare(a: {{left}}, b: {{right}}) -> bool => a {{op}} b

                static func Run() -> int {
                    let result = Compare(Number(), Number())
                    return Number.Calls
                }
            }
            """));
    }

    [Theory]
    [InlineData("==")]
    [InlineData("!=")]
    public void ExplicitNullableOperatorReceivesNullOperands(string op)
    {
        Assert.Equal(true, Run($$"""
            struct Number {
                static func ==(a: Number?, b: Number?) -> bool => true
                static func !=(a: Number?, b: Number?) -> bool => true
            }

            class Probe {
                static func Compare(a: Number?, b: Number?) -> bool => a {{op}} b

                static func Run() -> bool => Compare(null, Number()) && Compare(null, null)
            }
            """));
    }

    private static object? Run(string source)
    {
        var compilation = Compilation.Create("BinaryOperands", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        return loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null);
    }
}
