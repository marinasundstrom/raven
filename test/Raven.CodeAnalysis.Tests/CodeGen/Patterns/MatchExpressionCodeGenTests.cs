using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;

using Xunit;

using RavenSyntaxTree = Raven.CodeAnalysis.Syntax.SyntaxTree;

namespace Raven.CodeAnalysis.Tests;

public class MatchExpressionCodeGenTests
{
    [Fact]
    public void MatchExpression_WithValueTypeArm_EmitsAndRuns()
    {
        const string code = """
let value: object = 42
let result = match value {
    int i => i.ToString()
    _ => "None"
}

System.Console.WriteLine(result)
""";

        var output = EmitAndRun(code, "match_value_type");
        Assert.Equal("42", output);
    }

    [Fact]
    public void MatchExpression_AsReturnValue_EmitsAndRuns()
    {
        const string code = """
class Program {
    static func Main() {
        let describer = Describer()
        let zero = describer.Describe(0)
        let two = describer.Describe(2)
        System.Console.WriteLine(zero + "," + two)
    }
}

class Describer {
    public func Describe(value: int) -> string {
        return match value {
            0 => "zero"
            _ => value.ToString()
        }
    }
}
""";

        var output = EmitAndRun(code, "match_return_value");
        Assert.Equal("zero,2", output);
    }

    [Fact]
    public void MatchExpression_FinalCatchAll_EmitsAndRunsInReleaseMode()
    {
        const string code = """
class Program {
    static func Main() {
        System.Console.WriteLine(Describe(0) + "," + Describe(2))
    }

    static func Describe(value: int) -> string {
        return match value {
            0 => "zero"
            _ => "other"
        }
    }
}
""";

        var output = EmitAndRunRelease(code, "match_release_catch_all");
        Assert.Equal("zero,other", output);
    }

    [Fact]
    public void MatchExpression_WithTypeParameterConstrainedToClosedHierarchy_EmitsAndRuns()
    {
        const string code = """
sealed record class Shape permits Circle, Square {}
record class Circle(Radius: double) : Shape {}
record class Square(Side: double) : Shape {}

func Area<T>(shape: T) -> double
    where T: Shape {
    return match shape {
        Circle(let radius) => System.Math.PI * radius * radius
        Square(let side) => side * side
    }
}

func Main() {
    System.Console.WriteLine(Area(Circle(2.0)) == System.Math.PI * 4.0)
    System.Console.WriteLine(Area(Square(3.0)) == 9.0)
}
""";

        var output = EmitAndRun(code, "match_constrained_closed_hierarchy");
        Assert.Equal("True\nTrue", output);
    }

    [Fact]
    public void MatchExpression_SourceExhaustiveUnion_ThrowsWhenForcedDefaultCarrierDoesNotMatch()
    {
        const string code = """
class Program {
    public static func Describe(value: State) -> string {
        return match value {
            .On => "on"
            .Off => "off"
        }
    }
}

union State {
    case On
    case Off
}
""";

        var syntaxTree = RavenSyntaxTree.ParseText(code);
        var compilation = Compilation.Create("match_union_default_fallback", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, TestMetadataReferences.Default);
        var assembly = loaded.Assembly;
        var programType = assembly.GetType("Program", throwOnError: true)!;
        var stateType = assembly.GetType("State", throwOnError: true)!;
        var describe = programType.GetMethod("Describe", BindingFlags.Public | BindingFlags.Static)!;
        var defaultState = Activator.CreateInstance(stateType);

        var exception = Assert.Throws<TargetInvocationException>(() => describe.Invoke(null, [defaultState]));
        Assert.IsType<InvalidOperationException>(exception.InnerException);
    }

    [Fact]
    public void MatchExpression_WithStringLiteralPattern_MatchesExactValue()
    {
        const string code = """
let fooValue: string = "foo"
let foo = match fooValue {
    "foo" => "str"
    _ => "None"
}

let emptyValue: string = ""
let empty = match emptyValue {
    "foo" => "str"
    _ => "None"
}

System.Console.WriteLine(foo + "," + empty)
""";

        var output = EmitAndRun(code, "match_string_literal");
        Assert.Equal("str,None", output);
    }

    [Fact]
    public void MatchExpression_WithArrayCollectionPattern_EmitsAndRuns()
    {
        const string code = """
class Formatter {
    public func Describe(values: int[]) -> string {
        return match values {
            [let first, let second] => (first + second).ToString()
            _ => "none"
        }
    }
}

class Program {
    static func Main() {
        let formatter = Formatter()
        System.Console.WriteLine(formatter.Describe([2, 3]))
    }
}
""";

        var output = EmitAndRun(code, "match_array_collection_pattern");

        Assert.Equal("5", output);
    }

    [Fact]
    public void MatchExpression_WithArrayCollectionPatternMiddleRest_EmitsAndRuns()
    {
        const string code = """
class Formatter {
    public func Describe(values: int[]) -> string {
        return match values {
            [let first, ..let middle, let last] => (first + middle[0] + last).ToString()
            _ => "none"
        }
    }
}

class Program {
    static func Main() {
        let formatter = Formatter()
        System.Console.WriteLine(formatter.Describe([2, 3, 4]))
    }
}
""";

        var output = EmitAndRun(code, "match_array_collection_pattern_middle_rest");

        Assert.Equal("9", output);
    }

    [Theory]
    [InlineData("[]", "none")]
    [InlineData("[2]", "none")]
    [InlineData("[2, 4]", "2::4")]
    [InlineData("[2, 3, 4]", "2:3,:4")]
    [InlineData("[2, 3, 5, 4]", "2:3,5,:4")]
    public void MatchExpression_WithListCollectionPatternMiddleRest_EmitsAndRuns(string values, string expected)
    {
        var code = $$"""
import System.Collections.Generic.*

class Formatter {
    public func Describe(values: List<int>) -> string {
        return match values {
            [let first, ..let middle, let last] => {
                var description = first.ToString() + ":"
                for item in middle {
                    description = description + item.ToString() + ","
                }
                description + ":" + last.ToString()
            }
            _ => "none"
        }
    }
}

class Program {
    static func Main() {
        let formatter = Formatter()
        System.Console.WriteLine(formatter.Describe({{values}}))
    }
}
""";

        var output = EmitAndRun(code, "match_list_collection_pattern_middle_rest");

        Assert.Equal(expected, output);
    }

    [Fact]
    public void MatchExpression_WithArrayCollectionFixedSegment_EmitsAndRuns()
    {
        const string code = """
class Formatter {
    public func Describe(values: int[]) -> string {
        return match values {
            [..2 let start, let end] => (start[0] + start[1] + end).ToString()
            _ => "none"
        }
    }
}

class Program {
    static func Main() {
        let formatter = Formatter()
        System.Console.WriteLine(formatter.Describe([2, 3, 4]))
    }
}
""";

        var output = EmitAndRun(code, "match_array_collection_pattern_fixed_segment");

        Assert.Equal("9", output);
    }

    [Fact]
    public void MatchExpression_WithStringCollectionFixedSegment_EmitsAndRuns()
    {
        const string code = """
class Formatter {
    public func Describe(text: string) -> string {
        return match text {
            [let first, ..2 let middle, let last] => first.ToString() + ":" + middle + ":" + last.ToString()
            _ => "none"
        }
    }
}

class Program {
    static func Main() {
        let formatter = Formatter()
        System.Console.WriteLine(formatter.Describe("rune"))
    }
}
""";

        var output = EmitAndRun(code, "match_string_collection_pattern_fixed_segment");

        Assert.Equal("r:un:e", output);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_MatchExpression_AgreesWithPublicUnionCaseExtraction()
    {
        const string code = """
union Result<T, TError> {
    case Ok(value: T)
    case Error(message: TError)
}

class Formatter {
    public static func Success() -> Result<int, string> => .Ok(42)
    public static func Failure() -> Result<int, string> => .Error("bad")

    public func Format(result: Result<int, string>) -> string {
        return match result {
            .Ok(let value) => "ok ${value}"
            .Error(let message) => "error ${message}"
        }
    }
}
""";

        var syntaxTree = RavenSyntaxTree.ParseText(code);
        var compilation = Compilation.Create("match_union", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, TestMetadataReferences.Default);
        var assembly = loaded.Assembly;
        var formatterType = assembly.GetType("Formatter", throwOnError: true)!;
        var formatter = Activator.CreateInstance(formatterType);
        var format = formatterType.GetMethod("Format")!;
        var carrier = Assert.Single(format.GetParameters()).ParameterType;
        var extractors = carrier.GetMethods(BindingFlags.Public | BindingFlags.Instance)
            .Where(method => method.Name == "TryGetValue")
            .ToArray();
        Assert.Equal(2, extractors.Length);

        Check("Success", "Value", 42, "ok 42");
        Check("Failure", "Message", "bad", "error bad");

        void Check(string factory, string property, object payload, string expected)
        {
            var value = formatterType.GetMethod(factory)!.Invoke(null, null);
            Assert.Equal(expected, format.Invoke(formatter, [value]));

            var matches = 0;
            foreach (var extractor in extractors)
            {
                Assert.True(Assert.Single(extractor.GetParameters()).IsOut);
                object?[] arguments = [null];
                if (!(bool)extractor.Invoke(value, arguments)!)
                    continue;

                matches++;
                var variant = Assert.IsAssignableFrom<object>(arguments[0]);
                Assert.Equal(payload, variant.GetType().GetProperty(property)!.GetValue(variant));
            }
            Assert.Equal(1, matches);
        }
    }

    [Fact]
    public void MatchExpression_WithUnionIdentifierResult_ParsesNewlineSeparatedArms()
    {
        const string code = """
union Test {
    case Something(value: string)
    case Nothing
}

class Formatter {
    public func Describe(value: Test) -> string {
        return match value {
            .Something(let text) => text
            .Nothing => "none"
        }
    }
}

class Program {
    static func Main() {
        let formatter = Formatter()
        let something = Test.Something("hello")
        let nothing = Test.Nothing
        System.Console.WriteLine(formatter.Describe(something) + "," + formatter.Describe(nothing))
    }
}
""";

        var output = EmitAndRun(code, "match_union_identifier_expression");

        Assert.Equal("hello,none", output);
    }

    [Fact]
    public void MatchExpression_WithGenericUnionCases_EmitsAndRuns()
    {
        const string code = """
import System.*

let ok: Result<int, string> = .Ok(99)
let err = Result<int, string>.Error("boom")

System.Console.WriteLine(format(ok))
System.Console.WriteLine(format((Result<int, string>)err))

func format<T>(result: Result<T, string>) -> string {
    return match result {
        .Ok(let value) => "ok ${value}"
        .Error(let message) => "error '${message}'"
    }
}

union Result<T, TError> {
    case Ok(value: T)
    case Error(message: TError)
}
""";

        var output = EmitAndRun(code, "match_generic_union");

        Assert.Equal("ok 99\nerror 'boom'", output.Replace("\r\n", "\n", StringComparison.Ordinal));
    }

    [Fact]
    public void MatchExpression_ParameterlessUnionCase_AllowsOmittedInvocation()
    {
        const string code = """
union Test {
    case Something(value: string)
    case Nothing
}

class Program {
    static func describe(value: Test) -> string {
        return match value {
            .Something(let text) => text
            .Nothing => "none"
        }
    }

    static func Main() {
        let a = Test.Something("foo")
        let b = Test.Nothing
        System.Console.WriteLine(describe(a) + "," + describe(b))
    }
}
""";

        var output = EmitAndRun(code, "match_union_parameterless_instantiation");

        Assert.Equal("foo,none", output);
    }

    private static string EmitAndRun(string code, string assemblyName, params string[] additionalSources)
        => EmitAndRunCore(
            code,
            assemblyName,
            new CompilationOptions(OutputKind.ConsoleApplication),
            additionalSources);

    private static string EmitAndRunRelease(string code, string assemblyName)
        => EmitAndRunCore(
            code,
            assemblyName,
            new CompilationOptions(OutputKind.ConsoleApplication)
                .WithOptimizationLevel(OptimizationLevel.Release),
            []);

    private static string EmitAndRunCore(
        string code,
        string assemblyName,
        CompilationOptions options,
        params string[] additionalSources)
    {
        var syntaxTrees = new List<RavenSyntaxTree> { RavenSyntaxTree.ParseText(code) };

        foreach (var source in additionalSources)
            syntaxTrees.Add(RavenSyntaxTree.ParseText(source));

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create(assemblyName, options)
            .AddSyntaxTrees(syntaxTrees.ToArray())
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var entryPoint = assembly.EntryPoint;
        Assert.NotNull(entryPoint);

        var originalOut = Console.Out;
        using var writer = new StringWriter();
        Console.SetOut(writer);

        try
        {
            var parameters = entryPoint!.GetParameters();

            object?[]? arguments = parameters.Length switch
            {
                0 => null,
                1 => new object?[] { Array.Empty<string>() },
                _ => throw new InvalidOperationException("Unexpected entry point signature."),
            };

            entryPoint.Invoke(null, arguments);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        var output = writer.ToString();
        return output.ReplaceLineEndings("\n").TrimEnd('\n');
    }
}
