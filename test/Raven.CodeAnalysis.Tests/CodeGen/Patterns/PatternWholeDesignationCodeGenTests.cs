using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public class PatternWholeDesignationCodeGenTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetGuardedPatternChecksNestedCapturesOnlyAfterTheFirstTestSucceeds()
    {
        var output = CompileAndRun("""
            import System.Console.*

            union struct Choice {
                case Pair(first: int, second: int)
                case Empty
            }

            func Accept(first: int, second: int) -> bool {
                WriteLine(first)
                return second > first
            }

            func Read(value: Choice) -> int {
                return match value {
                    .Pair(let first when > 0, let second when Accept(first, second)) => first + second
                    .Pair(_, _) => 0
                    .Empty => 0
                }
            }

            func Main() {
                WriteLine(Read(.Pair(1, 41)))
                WriteLine(Read(.Pair(0, 3)))
                WriteLine(Read(.Pair(5, 2)))
                WriteLine(Read(.Empty))
            }
            """);
        Assert.Equal(["1", "42", "0", "5", "0", "0"], output);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetLogicalPatternsEvaluateInputOnceAndShortCircuitGetters()
    {
        var output = CompileAndRun("""
            import System.Console.*

            class Item(val Number: int) {
                val Checked: int {
                    get {
                        WriteLine("read")
                        return Number
                    }
                }
            }

            func Next(number: int) -> Item {
                WriteLine("next")
                return Item(number)
            }

            func Main() {
                WriteLine(Next(0) is { Number: 1 } and { Checked: 1 })
                WriteLine(Next(1) is { Number: 1 } or { Checked: 2 })
                WriteLine(Next(2) is not { Number: 1 } and { Checked: 2 })
            }
            """);
        Assert.Equal(["next", "False", "next", "True", "next", "read", "True"], output);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("class")]
    [InlineData("struct")]
    public void DotNetUnionCasePatternCapturesWholeCaseAndNestedValue(string kind)
    {
        var output = CompileAndRun($$"""
            import System.Console.*

            union {{kind}} Choice {
                case Pair(first: int, second: int)
                case Empty
            }

            func Read(value: object) -> int {
                if value is Choice.Pair(_, let second) whole {
                    return whole.First + second
                }
                return -1
            }

            func Typed(value: Choice) -> int {
                return match value {
                    .Pair(1, let second) => second
                    .Pair(_, _) => -2
                    .Empty => -1
                }
            }

            func Main() {
                let pair: Choice = .Pair(1, 41)
                let empty: Choice = .Empty
                WriteLine(Read(pair))
                WriteLine(Read(empty))
                WriteLine(Read("other"))
                WriteLine(Typed(pair))
                WriteLine(Typed(.Pair(0, 42)))
                WriteLine(Typed(empty))
            }
            """);
        Assert.Equal(["42", "-1", "-1", "41", "-2", "-1"], output);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void BareGenericPatternNameMatchesOnlyNonNullValues()
    {
        var output = CompileAndRun("""
            import System.Console.*

            class Box<T> {}

            func Check(value: Box<int>?) -> bool {
                return match value {
                    Box => true
                    _ => false
                }
            }

            func Main() {
                WriteLine(Check(Box<int>()))
                WriteLine(Check(null))
            }
            """);

        Assert.Equal(["True", "False"], output);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("Guid.Empty")]
    [InlineData(".Empty")]
    public void TargetTypedValuePatternComparesStaticReadonlyFieldAtRuntime(string pattern)
    {
        var output = CompileAndRun($$"""
            import System.*
            import System.Console.*

            func Check(value: Guid) -> bool {
                return match value {
                    {{pattern}} => true
                    _ => false
                }
            }

            func Main() {
                WriteLine(Check(Guid.Empty))
                WriteLine(Check(Guid("00000000-0000-0000-0000-000000000001")))
            }
            """);

        Assert.Equal(["True", "False"], output);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void ExplicitDeclarationPatternTestsTheMethodTypeArgumentAtRuntime()
    {
        var output = CompileAndRun("""
            import System.Console.*

            class Box<U> {}

            func Check<T>(value: Box<int>) -> bool {
                return value is Box<T> capture
            }

            func Main() {
                let value = Box<int>()
                WriteLine(Check<int>(value))
                WriteLine(Check<string>(value))
            }
            """);

        Assert.Equal(["True", "False"], output);
    }

    [Fact]
    public void IfPatternStatement_WithWholeDesignation_RunsWithMatchedTupleValue()
    {
        var code = """
import System.Console.*

func Main() {
    let point: (int, double) = (2, 1.5)
    if let (2, > 0.5) matched = point {
        WriteLine(matched.Item1)
    }
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["2"], output);
    }

    [Fact]
    public void ForPatternTarget_WithWholeDesignation_RunsWithIterationElement()
    {
        var code = """
import System.Console.*

let points: (int, double)[] = [(2, 1.0), (2, 0.25), (2, 3.0)]

for let (2, > 0.5) point in points {
    WriteLine(point.Item2)
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["1", "3"], output);
    }

    [Fact]
    public void IfPatternStatement_WithPropertyPattern_RunsWithCapturedMemberValue()
    {
        var code = """
import System.Console.*

record class Person(Name: string, Age: int)

class Program {
    static func Main() {
        let value: object = Person("Ada", 42)
        if let Person { Name: "Ada", Age: age } = value {
            WriteLine(age)
        }
    }
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["42"], output);
    }

    [Fact]
    public void IsPropertyPattern_WithExplicitValueComparison_UsesExistingValue()
    {
        var code = """
import System.Console.*

record class Person(Name: string)

class Program {
    static func Find(person: Person, name: string) -> string {
        if person is { Name: == name } {
            return "match"
        }

        return "miss"
    }

    static func Main() {
        WriteLine(Find(Person("Ada"), "Ada"))
        WriteLine(Find(Person("Grace"), "Ada"))
    }
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["match", "miss"], output);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("class")]
    [InlineData("struct")]
    public void IsDottedPropertyPattern_RunsLikeNestedPropertyPattern(string kind)
    {
        var code = $$"""
import System.Console.*

record {{kind}} SizeInfo(Size: int)
record class Foo(Item: SizeInfo?)

class Program {
    static func Matches(value: Foo) -> bool {
        return value is Foo { Item.Size: 2 }
    }

    static func Main() {
        WriteLine(Matches(Foo(SizeInfo(2))))
        WriteLine(Matches(Foo(SizeInfo(3))))
        WriteLine(Matches(Foo(null)))
    }
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["True", "False", "False"], output);
    }

    [Fact]
    public void WhilePatternStatement_WithTuplePattern_RunsWithCapturedValue()
    {
        var code = """
import System.Console.*

class Program {
    static var index = 0

    static func Next() -> (string, int) {
        index = index + 1
        if index < 4 {
            return ("Ok", index)
        }

        return ("Done", 0)
    }

    static func Main() {
        var total = 0
        while let ("Ok", value) = Next() {
            total = total + value
        }

        WriteLine(total)
    }
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["6"], output);
    }

    [Fact]
    public void WhilePatternStatement_WithUnionCasePattern_RunsWithCapturedValue()
    {
        var code = """
import System.Console.*

union Result<T> {
    case Ok(value: T)
    case Done
}

class Program {
    static var index = 0

    static func Next() -> Result<int> {
        index = index + 1
        if index < 4 {
            return .Ok(index)
        }

        return .Done
    }

    static func Main() {
        var total = 0
        while let .Ok(value) = Next() {
            total = total + value
        }

        WriteLine(total)
    }
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["6"], output);
    }

    [Fact]
    public void IsPattern_WithUnionTypeAndContainedValue_RunsSuccessfully()
    {
        var code = """
import System.Console.*

record class Dog(Name: string)
record class Cat(Lives: int)

union Pet(Dog | Cat)

func Main() {
    let pet: Pet = Cat(9)

    if pet is Pet {
        WriteLine("got a pet")
    }

    if pet is Cat { Lives: > 0 } let cat {
        WriteLine("cat has ${cat.Lives} lives")
    }
}
""";

        var output = CompileAndRun(code);
        Assert.Equal(["got a pet", "cat has 9 lives"], output);
    }

    private static string[] CompileAndRun(string code, OutputKind outputKind = OutputKind.ConsoleApplication)
    {
        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("pattern-whole-designation", new CompilationOptions(outputKind))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var entryPoint = loaded.Assembly.EntryPoint!;

        var originalOut = Console.Out;
        using var writer = new StringWriter();
        try
        {
            Console.SetOut(writer);
            var parameters = entryPoint.GetParameters().Length == 0
                ? null
                : new object?[] { Array.Empty<string>() };
            entryPoint.Invoke(null, parameters);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        return writer.ToString().Split(Environment.NewLine, StringSplitOptions.RemoveEmptyEntries);
    }
}
