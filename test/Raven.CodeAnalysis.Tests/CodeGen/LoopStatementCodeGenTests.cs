using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

public sealed class LoopStatementCodeGenTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_StackedLoopLabelsShareDestinationsAcrossFinally()
    {
        const string code = """
            class Runner {
                static func Run() -> int {
                    var log = 0
                    first: second: for i in 1..4 {
                        for j in 0..2 {
                            try {
                                if i == 1 {
                                    continue first
                                }
                                break second
                            } finally {
                                log = log * 10 + i
                            }
                        }
                    }
                    return log
                }
            }
            """;

        using var loaded = EmitAssembly(code);
        var run = loaded.Assembly.GetType("Runner", throwOnError: true)!.GetMethod("Run")!;
        Assert.Equal(12, run.Invoke(null, null));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("break", 1)]
    [InlineData("continue", 123)]
    public void LabeledTransferRunsFinallyBeforeReachingOuterLoop(string transfer, int expected)
    {
        var code = $$"""
            class Runner {
                static func Run() -> int {
                    var log = 0
            outer:  for i in 1..4 {
                        for j in 0..2 {
                            try {
                                if j == 0 {
                                    {{transfer}} outer
                                }
                            } finally {
                                log = log * 10 + i
                            }
                        }
                    }
                    return log
                }
            }
            """;

        using var loaded = EmitAssembly(code);
        var run = loaded.Assembly.GetType("Runner", throwOnError: true)!.GetMethod("Run")!;
        Assert.Equal(expected, run.Invoke(null, null));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("continue", 8)]
    [InlineData("break", 1)]
    public void DotNet_RangeMatchTransfer_SkipsAssignmentAndRemainder(string transfer, int expected)
    {
        var code = $$"""
class Runner {
    static func Run() -> int {
        var total = 0
        for i in 1..5 {
            let item: int = i match {
                2 => {
                    {{transfer}}
                }
                _ => i
            }
            total += item
        }
        return total
    }
}
""";

        using var loaded = EmitAssembly(code);
        var run = loaded.Assembly.GetType("Runner", throwOnError: true)!.GetMethod("Run")!;
        Assert.Equal(expected, run.Invoke(null, null));
    }

    [Fact]
    public void LoopStatement_WithBreak_EmitsAndRuns()
    {
        const string code = """
class Runner {
    public static func Run() -> int {
        var value = 0

        loop {
            value = value + 1

            if value == 3 {
                break
            }
        }

        return value
    }
}
""";

        using var loaded = EmitAssembly(code);
        var type = loaded.Assembly.GetType("Runner", throwOnError: true)!;
        var run = type.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;

        Assert.Equal(3, run.Invoke(null, Array.Empty<object>()));
    }

    [Fact]
    public void LabeledBreak_TargetsOuterLoop()
    {
        const string code = """
class Runner {
    public static func Run() -> int {
        var value = 0

outer:  loop {
            value = value + 1

            loop {
                break outer
            }

            value = 100
        }

        return value
    }
}
""";

        using var loaded = EmitAssembly(code);
        var type = loaded.Assembly.GetType("Runner", throwOnError: true)!;
        var run = type.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;

        Assert.Equal(1, run.Invoke(null, Array.Empty<object>()));
    }

    [Fact]
    public void LabeledContinue_TargetsOuterLoop()
    {
        const string code = """
class Runner {
    public static func Run() -> int {
        var value = 0

outer:  loop {
            value = value + 1

            if value == 3 {
                break
            }

            loop {
                continue outer
            }

            value = 100
        }

        return value
    }
}
""";

        using var loaded = EmitAssembly(code);
        var type = loaded.Assembly.GetType("Runner", throwOnError: true)!;
        var run = type.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;

        Assert.Equal(3, run.Invoke(null, Array.Empty<object>()));
    }

    [Fact]
    public void LabeledBreak_TargetsOuterForLoop()
    {
        const string code = """
class Runner {
    public static func Run() -> int {
        var value = 0

outer:  for i in 0..5 {
            value = value + 1

            loop {
                break outer
            }

            value = 100
        }

        return value
    }
}
""";

        using var loaded = EmitAssembly(code);
        var type = loaded.Assembly.GetType("Runner", throwOnError: true)!;
        var run = type.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;

        Assert.Equal(1, run.Invoke(null, Array.Empty<object>()));
    }

    [Fact]
    public void LabeledContinue_TargetsOuterForLoop()
    {
        const string code = """
class Runner {
    public static func Run() -> int {
        var value = 0

outer:  for i in 0..3 {
            value = value + 1

            loop {
                continue outer
            }

            value = 100
        }

        return value
    }
}
""";

        using var loaded = EmitAssembly(code);
        var type = loaded.Assembly.GetType("Runner", throwOnError: true)!;
        var run = type.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;

        Assert.Equal(3, run.Invoke(null, Array.Empty<object>()));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_ChainedWhileLabelsRemainVisibleInsideRetainedFor()
    {
        const string code = """
            class Runner {
                static func Run() -> int {
                    var rounds = 0
                    var visits = 0
                    outer: alias: while rounds < 4 {
                        rounds += 1
                        for i in 0..4 {
                            if i == 0 {
                                continue
                            }
                            visits += 1
                            if rounds == 1 {
                                continue outer
                            }
                            break alias
                        }
                        visits += 100
                    }
                    return rounds * 10 + visits
                }
            }
            """;

        using var loaded = EmitAssembly(code);
        var run = loaded.Assembly.GetType("Runner", throwOnError: true)!.GetMethod("Run")!;
        Assert.Equal(22, run.Invoke(null, null));
    }

    private static TestAssemblyLoader.LoadedAssembly EmitAssembly(string code)
    {
        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("loop-statement", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        return TestAssemblyLoader.LoadFromStream(peStream, references);
    }
}
