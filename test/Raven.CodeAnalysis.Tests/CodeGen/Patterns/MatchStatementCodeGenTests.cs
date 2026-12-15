using System;
using System.IO;
using System.Linq;
using System.Reflection;

using Microsoft.CodeAnalysis;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

using RavenSyntaxTree = Raven.CodeAnalysis.Syntax.SyntaxTree;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class MatchStatementCodeGenTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_MatchStatementRunsOnlyTheSelectedAssignmentBeforeContinuing()
    {
        const string code = """
            func evaluate(flag: bool) -> int {
                var result = 0
                match flag {
                    true => result = 1
                    _ => result = 2
                }
                return result
            }

            System.Console.WriteLine(evaluate(true))
            System.Console.WriteLine(evaluate(false))
            """;

        Assert.Equal("1\n2", EmitAndRun(code, "match_statement_final_discard"));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_MatchExpressionEvaluatesInputOnceAndReturnsTheSelectedValue()
    {
        const string code = """
            func next(value: int) -> int {
                System.Console.WriteLine("input")
                return value
            }

            func evaluate(value: int) -> int {
                let result = match next(value) {
                    1 => 10
                    _ => 0
                }
                return result
            }

            System.Console.WriteLine(evaluate(1))
            System.Console.WriteLine(evaluate(2))
            """;

        Assert.Equal("input\n10\ninput\n0", EmitAndRun(code, "match_expression_final_discard"));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_FailedGuardCannotReplaceTheMatchedValue()
    {
        const string code = """
            class Probe {
                static func Change(out value: int) -> bool {
                    value = 2
                    return false
                }

                static func Run() {
                    var value = 1
                    match value {
                        1 when Change(out value) => System.Console.WriteLine("guard")
                        1 => System.Console.WriteLine("original")
                        _ => System.Console.WriteLine("changed")
                    }
                    System.Console.WriteLine(value)

                    value = 1
                    let result = value match {
                        1 when Change(out value) => "guard"
                        1 => "original"
                        _ => "changed"
                    }
                    System.Console.WriteLine(result)
                    System.Console.WriteLine(value)
                }
            }

            Probe.Run()
            """;

        Assert.Equal("original\n2\noriginal\n2", EmitAndRun(code, "match_failed_guard_snapshot"));
    }

    [Fact]
    public void MatchStatement_WithUnitArms_AtTopLevel_EmitsAndRuns()
    {
        const string code = """
let condition = true

match condition {
    true => System.Console.WriteLine("ok")
    false => System.Console.WriteLine("nope")
}
""";

        var output = EmitAndRun(code, "match_statement_unit_top_level");
        Assert.Equal("ok", output);
    }

    [Fact]
    public void MatchExpression_ReturnedFromFunction_EmitsAndRuns()
    {
        const string code = """
import System.*

func ping(name: string) -> int {
    return match name {
        "Bob" | "bob" => 1
        _ => 0
    }
}

Console.WriteLine(ping("bob"))
Console.WriteLine(ping("alice"))
""";

        var output = EmitAndRun(code, "match_statement_return_expr_arms");
        Assert.Equal("1\n0", output);
    }

    [Fact]
    public void MatchStatement_SourceExhaustiveUnion_ThrowsWhenForcedDefaultCarrierDoesNotMatch()
    {
        const string code = """
class Program {
    public static func Touch(value: State) -> unit {
        match value {
            .On => ()
            .Off => ()
        }
    }
}

union State {
    case On
    case Off
}
""";

        var syntaxTree = RavenSyntaxTree.ParseText(code);

        var compilation = Compilation.Create("match_statement_union_default_fallback", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(RuntimeMetadataReferences);

        compilation.EnsureSetup();

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
        var programType = assembly.GetType("Program", throwOnError: true)!;
        var stateType = assembly.GetType("State", throwOnError: true)!;
        var touch = programType.GetMethod("Touch", BindingFlags.Public | BindingFlags.Static)!;
        var defaultState = Activator.CreateInstance(stateType);

        var exception = Assert.Throws<TargetInvocationException>(() => touch.Invoke(null, [defaultState]));
        Assert.IsType<InvalidOperationException>(exception.InnerException);
    }

    private static string EmitAndRun(string code, string assemblyName)
    {
        var syntaxTree = RavenSyntaxTree.ParseText(code);

        var compilation = Compilation.Create(assemblyName, new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(RuntimeMetadataReferences);

        compilation.EnsureSetup();

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var assembly = Assembly.Load(peStream.ToArray());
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
                1 => [Array.Empty<string>()],
                _ => throw new InvalidOperationException("Unexpected entry point signature."),
            };

            entryPoint.Invoke(null, arguments);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        return writer.ToString().ReplaceLineEndings("\n").TrimEnd('\n');
    }

    private static readonly MetadataReference[] RuntimeMetadataReferences = GetRuntimeMetadataReferences();

    private static MetadataReference[] GetRuntimeMetadataReferences()
    {
        var tpa = AppContext.GetData("TRUSTED_PLATFORM_ASSEMBLIES") as string;
        if (string.IsNullOrEmpty(tpa))
            return TestMetadataReferences.Default;

        return tpa
            .Split(Path.PathSeparator)
            .Where(path => !string.IsNullOrEmpty(path))
            .Distinct(StringComparer.OrdinalIgnoreCase)
            .Select(MetadataReference.CreateFromFile)
            .ToArray();
    }
}
