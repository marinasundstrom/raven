using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Reflection;
using System.Threading;
using System.Threading.Tasks;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.CodeGen.Async;

[Trait("Target", "DotNet")]
public sealed class AsyncIteratorCancellationCodeGenTests
{
    [Fact]
    public async Task AsyncIterator_LoopReadsCapturedTokenAfterAwait()
    {
        const string code = """
            import System.Collections.Generic.*
            import System.Runtime.CompilerServices.*
            import System.Threading.*
            import System.Threading.Tasks.*

            class Counter {
                async func Values([EnumeratorCancellation] token: CancellationToken) -> IAsyncEnumerable<int> {
                    while !token.IsCancellationRequested {
                        yield 1
                        await Task.Delay(1)
                    }
                }
            }
            """;

        var method = CompileValuesMethod(code);
        var instance = Activator.CreateInstance(method.DeclaringType!)!;
        var values = (IAsyncEnumerable<int>)method.Invoke(instance, [CancellationToken.None])!;
        using var cts = new CancellationTokenSource();
        await using var enumerator = values.GetAsyncEnumerator(cts.Token);

        Assert.True(await enumerator.MoveNextAsync());
        cts.Cancel();
        Assert.False(await enumerator.MoveNextAsync());
    }

    [Fact]
    public async Task AsyncIterator_IncompleteAwait_ReturnsPendingMoveNextWithoutBlocking()
    {
        const string code = """
import System.Collections.Generic.*
import System.Runtime.CompilerServices.*
import System.Threading.*
import System.Threading.Tasks.*

class Counter {
    async func Values([EnumeratorCancellation] cancellationToken: CancellationToken) -> IAsyncEnumerable<int> {
        yield 1
        await Task.Delay(5000, cancellationToken)
        yield 2
    }
}
""";

        var method = CompileValuesMethod(code);
        var instance = Activator.CreateInstance(method.DeclaringType!)!;

        Assert.Contains(
            method.GetCustomAttributesData(),
            attribute => attribute.AttributeType.FullName == "System.Runtime.CompilerServices.AsyncIteratorStateMachineAttribute");

        using var cts = new CancellationTokenSource();
        var values = (IAsyncEnumerable<int>)method.Invoke(instance, new object[] { cts.Token })!;
        await using var enumerator = values.GetAsyncEnumerator();

        Assert.True(await enumerator.MoveNextAsync());

        var stopwatch = Stopwatch.StartNew();
        var pendingMove = enumerator.MoveNextAsync();
        stopwatch.Stop();

        Assert.False(pendingMove.IsCompleted);
        Assert.True(stopwatch.Elapsed < TimeSpan.FromSeconds(1), $"MoveNextAsync blocked for {stopwatch.Elapsed}.");

        cts.Cancel();
        await Assert.ThrowsAnyAsync<OperationCanceledException>(async () => _ = await pendingMove);
    }

    [Fact]
    public async Task AsyncIterator_EnumeratorCancellationAttribute_UsesGetAsyncEnumeratorToken()
    {
        const string code = """
import System.Collections.Generic.*
import System.Runtime.CompilerServices.*
import System.Threading.*

class Counter {
    async func Values([EnumeratorCancellation] cancellationToken: CancellationToken) -> IAsyncEnumerable<int> {
        yield 1
        if cancellationToken.IsCancellationRequested {
            return
        }

        yield 2
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Counter", throwOnError: true)!;
        var instance = Activator.CreateInstance(type)!;
        var method = type.GetMethod("Values", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)!;

        var values = (IAsyncEnumerable<int>)method.Invoke(instance, new object[] { default(CancellationToken) })!;
        using var cts = new CancellationTokenSource();
        await using var enumerator = values.GetAsyncEnumerator(cts.Token);

        Assert.True(await enumerator.MoveNextAsync());
        Assert.Equal(1, enumerator.Current);

        cts.Cancel();

        Assert.False(await enumerator.MoveNextAsync());
    }

    [Fact]
    public async Task AsyncIterator_EnumeratorCancellationAttribute_PreservesDirectMethodToken()
    {
        const string code = """
import System.Collections.Generic.*
import System.Runtime.CompilerServices.*
import System.Threading.*
import System.Threading.Tasks.*

class Counter {
    async func Values([EnumeratorCancellation] cancellationToken: CancellationToken) -> IAsyncEnumerable<int> {
        yield 1
        await Task.Delay(5000, cancellationToken)
        yield 2
    }
}
""";

        var method = CompileValuesMethod(code);
        var instance = Activator.CreateInstance(method.DeclaringType!)!;

        using var cts = new CancellationTokenSource();
        var values = (IAsyncEnumerable<int>)method.Invoke(instance, new object[] { cts.Token })!;
        await using var enumerator = values.GetAsyncEnumerator();

        Assert.True(await enumerator.MoveNextAsync());
        Assert.Equal(1, enumerator.Current);

        cts.Cancel();

        await Assert.ThrowsAnyAsync<OperationCanceledException>(async () => _ = await enumerator.MoveNextAsync());
    }

    [Fact]
    public async Task DotNetEqualTokensPreserveOriginalIdentity()
    {
        const string code = """
import System.Collections.Generic.*
import System.Runtime.CompilerServices.*
import System.Threading.*

class Counter {
    async func Values([EnumeratorCancellation] cancellationToken: CancellationToken) -> IAsyncEnumerable<CancellationToken> {
        yield cancellationToken
    }
}
""";

        var method = CompileValuesMethod(code);
        var instance = Activator.CreateInstance(method.DeclaringType!)!;
        using var source = new CancellationTokenSource();
        var values = (IAsyncEnumerable<CancellationToken>)method.Invoke(instance, [source.Token])!;
        await using var enumerator = values.GetAsyncEnumerator(source.Token);
        Assert.True(await enumerator.MoveNextAsync());
        Assert.Equal(source.Token, enumerator.Current);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public async Task DotNetLinkedTokensObserveEitherCancellationSource(bool cancelMethodToken)
    {
        const string code = """
import System.Collections.Generic.*
import System.Runtime.CompilerServices.*
import System.Threading.*
import System.Threading.Tasks.*

class Counter {
    async func Values([EnumeratorCancellation] cancellationToken: CancellationToken) -> IAsyncEnumerable<int> {
        yield 1
        await Task.Delay(5000, cancellationToken)
        yield 2
    }
}
""";

        var method = CompileValuesMethod(code);
        var instance = Activator.CreateInstance(method.DeclaringType!)!;

        using var methodCts = new CancellationTokenSource();
        var values = (IAsyncEnumerable<int>)method.Invoke(instance, new object[] { methodCts.Token })!;

        using var enumeratorCts = new CancellationTokenSource();
        await using var enumerator = values.GetAsyncEnumerator(enumeratorCts.Token);

        Assert.True(await enumerator.MoveNextAsync());
        Assert.Equal(1, enumerator.Current);

        (cancelMethodToken ? methodCts : enumeratorCts).Cancel();

        await Assert.ThrowsAnyAsync<OperationCanceledException>(async () => _ = await enumerator.MoveNextAsync());
    }

    private static MethodInfo CompileValuesMethod(string code)
    {
        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Counter", throwOnError: true)!;
        return type.GetMethod("Values", BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic)!;
    }
}
