using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using System.Threading.Tasks;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public sealed class TryExpressionCodeGenTests
{

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_TryBlock_DisposesBeforeSuccessFailureAndEarlyReturn()
    {
        const string code = """
            import System.*
            import System.Text.*

            class Resource(log: StringBuilder) : IDisposable {
                func Dispose() -> unit {
                    log.Append("disposed")
                }
            }

            class Runner {
                static func Run(log: StringBuilder, mode: int) -> string {
                    let result = try {
                        use resource = Resource(log)
                        if mode == 2 {
                            return "early"
                        }
                        if mode == 1 {
                            throw InvalidOperationException("bad")
                        }
                        42
                    }
                    return result match {
                        .Ok(let value) => "$log:$value"
                        .Failure(let error) => "$log:${error.Message}"
                    }
                }
            }
            """;

        var references = GetReferencesWithRavenCore();
        var compilation = Compilation.Create(
            "try-block-disposal",
            [SyntaxTree.ParseText(code)],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        stream.Position = 0;
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var run = loaded.Assembly.GetType("Runner")!.GetMethod("Run")!;
        var log = new System.Text.StringBuilder();
        Assert.Equal("disposed:42", run.Invoke(null, [log, 0]));
        Assert.Equal("disposed:bad", run.Invoke(null, [log.Clear(), 1]));
        Assert.Equal("early", run.Invoke(null, [log.Clear(), 2]));
        Assert.Equal("disposed", log.ToString());
    }

    [Fact]
    public void TryPropagation_AdaptsThrowingApiOnSuccessAndFailure()
    {
        const string code = """
import System.*

class Runner {
    static func Import(text: string) -> Result<int, Exception> {
        let value = (try Convert.ToInt32(text))?
        return .Ok(value)
    }

    static func Run(text: string) -> string {
        return Import(text) match {
            .Ok(let value) => "value: $value"
            .Failure(let error) => "error: ${error.Message}"
        }
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = GetReferencesWithRavenCore();
        var compilation = Compilation.Create(
            "try-propagation-throwing-api",
            [syntaxTree],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        peStream.Position = 0;
        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var run = loaded.Assembly.GetType("Runner")!.GetMethod(
            "Run",
            BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Static)!;

        Assert.Equal("value: 42", run.Invoke(null, ["42"]));
        Assert.StartsWith("error: ", Assert.IsType<string>(run.Invoke(null, ["expired"])));
    }

    [Fact]
    public async Task TryPropagation_WithResultOperand_ReturnsSuccessAndCapturedFailure()
    {
        const string code = """
import System.*
import System.Threading.Tasks.*

class Runner {
    static async func Test(throwExc: bool) -> Task<Result<int, Exception>> {
        let x = ((try await Action2(throwExc))?)?
        return .Ok(x + 2)
    }

    static async func Action2(throwExc: bool) -> Task<Result<int, Exception>> {
        await Task.Delay(1)
        if throwExc {
            throw Exception("Boom!")
        }

        return .Ok(40)
    }
    static async func Run(fail: bool) -> Task<string> {
        let result = await Test(fail)
        return match result {
            .Ok(let value) => "ok:" + value.ToString()
            .Failure(let error) => "error:" + error.Message
        }
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = GetReferencesWithRavenCore();
        var compilation = Compilation.Create(
            "try-propagation-result-operand",
            [syntaxTree],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var stream = new MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var run = loaded.Assembly.GetType("Runner")!.GetMethod("Run")!;
        foreach (var fail in new[] { false, true })
        {
            var task = Assert.IsAssignableFrom<Task<string>>(run.Invoke(null, [fail]));
            Assert.Equal(fail ? "error:Boom!" : "ok:42", await task.WaitAsync(TimeSpan.FromSeconds(10)));
        }
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void GenericArrayTryExpression_ReturnsEmptyArrayPayload()
    {
        const string code = """
namespace System

union Result<T, E> {
    case Ok(value: T)
    case Error(error: E)
}

namespace Example

import System.*

class Runner {
    static func Wrap<T>() -> Result<T[], Exception> {
        try Array.Empty<T>()
    }
    static func Fail<T>() -> T[] {
        throw InvalidOperationException()
    }
    static func WrapFailure<T>() -> Result<T[], Exception> {
        try Fail<T>()
    }
    static func RunFailure() -> bool {
        return match WrapFailure<string>() {
            .Ok(let values) => false
            .Error(let error) => error is InvalidOperationException
        }
    }
    static func Run() -> int {
        return match Wrap<int>() {
            .Ok(let values) => values.Length
            .Error(let error) => -1
        }
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
            "generic-array-try-expression",
            [syntaxTree],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var runner = loaded.Assembly.GetType("Example.Runner", throwOnError: true)!;
        Assert.Equal(0, runner.GetMethod("Run")!.Invoke(null, null));
        Assert.Equal(true, runner.GetMethod("RunFailure")!.Invoke(null, null));
    }

    [Theory]
    [InlineData(0, "value:42", "value:42", false)]
    [InlineData(0, "value:42", "value:42", true)]
    [InlineData(1, "handled:returned", "error:returned", false)]
    [InlineData(1, "handled:returned", "error:returned", true)]
    [InlineData(2, "error:thrown", "error:thrown", false)]
    [InlineData(2, "error:thrown", "error:thrown", true)]
    public void ExplicitPropagation_PreservesOrPropagatesInnerFailure(int mode, string preserved, string flattened, bool shorthand)
    {
        var code = """
import System.*
class Runner {
    static func Read(mode: int) -> Result<int, Exception> {
        if mode == 1 { return .Failure(Exception("returned")) }
        if mode == 2 { throw Exception("thrown") }
        return .Ok(42)
    }
    static func Preserve(mode: int) -> Result<string, Exception> {
        let inner = (try Read(mode))?
        return .Ok(inner match {
            .Ok(let value) => "value:" + value.ToString()
            .Failure(let error) => "handled:" + error.Message
        })
    }
    static func Flatten(mode: int) -> Result<string, Exception> {
        let value = ((try Read(mode))?)?
        return .Ok("value:" + value.ToString())
    }
    static func Run(mode: int, flatten: bool) -> string {
        let result = if flatten { Flatten(mode) } else { Preserve(mode) }
        return result match {
            .Ok(let text) => text
            .Failure(let error) => "error:" + error.Message
        }
    }
}
""";
        if (shorthand)
            code = code.Replace("(try Read(mode))?", "try Read(mode)?");
        var references = GetReferencesWithRavenCore();
        var compilation = Compilation.Create("explicit-try-propagation", [SyntaxTree.ParseText(code)],
            references, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        var run = loaded.Assembly.GetType("Runner")!.GetMethod("Run")!;
        Assert.Equal(preserved, run.Invoke(null, [mode, false]));
        Assert.Equal(flattened, run.Invoke(null, [mode, true]));
    }

    private static MetadataReference[] GetReferencesWithRavenCore()
    {
        var corePath = Path.Combine(AppContext.BaseDirectory, "Raven.Core.dll");
        if (!File.Exists(corePath))
            return TestMetadataReferences.Default;

        return [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(corePath)];
    }
}
