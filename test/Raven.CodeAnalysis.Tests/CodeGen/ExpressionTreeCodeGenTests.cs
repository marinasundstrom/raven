using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ExpressionTreeCodeGenTests
{
    [Theory]
    [InlineData("System.Func<int, int>", false)]
    [InlineData("Expression<System.Func<int, int>>", true)]
    public void DotNet_NullableCallableParameterPreservesCaptureAndTarget(string target, bool tree)
    {
        var code = $$"""
            import System.*
            import System.Linq.Expressions.*

            class Factory {
                static func Keep(value: {{target}}?) -> {{target}}? => value

                static func Build(offset: int) -> {{target}}? {
                    return Keep((x: int) => x + offset)
                }
            }
            """;

        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("nullable-callable", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var build = loaded.Assembly.GetType("Factory", throwOnError: true)!.GetMethod("Build")!;
        var value = build.Invoke(null, [5]);
        var add = tree
            ? Assert.IsAssignableFrom<System.Linq.Expressions.Expression<Func<int, int>>>(value).Compile()
            : Assert.IsType<Func<int, int>>(value);
        Assert.Equal(12, add(7));
    }

    [Fact]
    public void DotNet_LambdaReturnedAsObjectRemainsCallable()
    {
        const string code = """
            import System.*

            class Factory {
                static func Build() -> object {
                    return (value: int) => value + 1
                }
            }
            """;

        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("boxed-lambda", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var build = loaded.Assembly.GetType("Factory", throwOnError: true)!.GetMethod("Build")!;
        var callback = Assert.IsAssignableFrom<Delegate>(build.Invoke(null, null));
        Assert.Equal(42, callback.DynamicInvoke(41));
    }

    [Fact]
    public void DotNet_ExpressionTreePreservesParameterIdentityOrderAndCapturedValues()
    {
        const string code = """
            import System.*
            import System.Linq.Expressions.*

            class Calculator {
                static func Build(offset: int) -> Expression<System.Func<int, int, int>> {
                    let tree: Expression<System.Func<int, int, int>> = (x: int, y: int) => (y - x) * x + offset
                    return tree
                }
            }
            """;

        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("tree-order", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(code))
            .AddReferences(references);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var build = loaded.Assembly.GetType("Calculator", throwOnError: true)!.GetMethod("Build")!;
        var tree = Assert.IsAssignableFrom<System.Linq.Expressions.Expression<Func<int, int, int>>>(build.Invoke(null, [5]));
        Assert.Equal(new[] { "x", "y" }, tree.Parameters.Select(parameter => parameter.Name));
        var calculate = tree.Compile();
        Assert.Equal(17, calculate(3, 7));
        Assert.Equal(-23, calculate(7, 3));
    }

    [Fact]
    public void ExpressionTree_LambdaCompile_Runs()
    {
        const string code = """
import System.*
import System.Linq.Expressions.*

class Checker {
    func Eval(value: int) -> bool {
        let tree: Expression<System.Func<int, bool>> = (x: int) => x > 0
        let compiled = tree.Compile()
        return compiled(value)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var checkerType = loaded.Assembly.GetType("Checker", throwOnError: true)!;
        var instance = Activator.CreateInstance(checkerType)!;
        var eval = checkerType.GetMethod("Eval", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)!;

        Assert.True((bool)eval.Invoke(instance, [5])!);
        Assert.False((bool)eval.Invoke(instance, [-1])!);
    }

    [Fact]
    public void ExpressionTree_OnlyLambda_DoesNotEmitLambdaMethod()
    {
        const string code = """
import System.*
import System.Linq.Expressions.*

class Checker {
    func Build() -> Expression<System.Func<int, bool>> {
        let tree: Expression<System.Func<int, bool>> = (x: int) => x > 0
        return tree
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var checkerType = loaded.Assembly.GetType("Checker", throwOnError: true)!;
        var methods = checkerType.GetMethods(BindingFlags.Instance | BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic);

        Assert.DoesNotContain(methods, method => method.Name.Contains("<lambda_", StringComparison.Ordinal));
    }

    [Fact]
    public void ExpressionTree_LambdaInsideAsyncMethod_EmitsAndRuns()
    {
        const string code = """
import System.*
import System.Threading.Tasks.*
import System.Linq.Expressions.*

class QueryHost {
    static func Use(selector: Expression<System.Func<int, int>>) -> int {
        let compiled = selector.Compile()
        return compiled(41)
    }
}

class Demo {
    async func Run() -> Task<int> {
        let seed = await Task.FromResult(1)
        return QueryHost.Use(x => x + seed)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var demoType = loaded.Assembly.GetType("Demo", throwOnError: true)!;
        var instance = Activator.CreateInstance(demoType)!;
        var run = demoType.GetMethod("Run", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)!;
        var task = (Task<int>)run.Invoke(instance, Array.Empty<object>())!;

        Assert.Equal(42, task.GetAwaiter().GetResult());
    }

    [Fact]
    public void ExpressionTree_LambdaInsideAsyncLambdaCapturingLambdaParameter_EmitsAndRuns()
    {
        const string code = """
import System.*
import System.Threading.Tasks.*
import System.Linq.Expressions.*

class QueryHost {
    static async func Use(id: Guid, predicate: Expression<System.Func<Guid, bool>>) -> Task<int> {
        let compiled = predicate.Compile()
        if compiled(id) {
            return await Task.FromResult(1)
        }

        return await Task.FromResult(0)
    }
}

class Demo {
    static func Register(handler: System.Func<Guid, Task<int>>) -> System.Func<Guid, Task<int>> {
        return handler
    }

    static async func Run(id: Guid) -> Task<int> {
        let handler = Register(async func (captured: Guid) -> Task<int> {
            return await QueryHost.Use(captured, candidate => candidate == captured)
        })

        return await handler(id)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var demoType = loaded.Assembly.GetType("Demo", throwOnError: true)!;
        var run = demoType.GetMethod("Run", BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic)!;
        var id = Guid.NewGuid();
        var task = (Task<int>)run.Invoke(null, [id])!;

        Assert.Equal(1, task.GetAwaiter().GetResult());
    }
}
