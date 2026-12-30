using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text;
using System.Text.Json;
using System.Text.Json.Serialization;
using System.Threading.Tasks;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class RuntimeSymbolResolverTests
{
    [Fact]
    public async Task DotNet_GenericMethodInvocation_UsesMethodOwnedTypeParameter()
    {
        using var loaded = Emit("""
            import System.Threading.Tasks.*

            class C {
                static func Wrap<T>(value: T) -> Task<T> {
                    return Task.FromResult(value)
                }
            }
            """);
        var wrap = GetMethod(loaded, "Wrap");
        AssertGenericTaskSignature(wrap);
        var task = Assert.IsAssignableFrom<Task<int>>(wrap.MakeGenericMethod(typeof(int)).Invoke(null, [42]));
        Assert.Equal(42, await task);
    }

    [Fact]
    public async Task DotNet_AsyncGenericMethod_PreservesTypeAndValueAcrossSuspension()
    {
        using var loaded = Emit("""
            import System.Threading.Tasks.*

            async func Compute<T>(value: T, ready: Task) -> Task<T> {
                await ready
                return value
            }
            """);
        var compute = GetMethod(loaded, "Compute");
        AssertGenericTaskSignature(compute);
        var gate = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);
        var number = Assert.IsAssignableFrom<Task<int>>(compute.MakeGenericMethod(typeof(int)).Invoke(null, [42, gate.Task]));
        var text = Assert.IsAssignableFrom<Task<string>>(compute.MakeGenericMethod(typeof(string)).Invoke(null, ["hello", gate.Task]));
        Assert.False(number.IsCompleted);
        Assert.False(text.IsCompleted);
        gate.SetResult();
        Assert.Equal(42, await number);
        Assert.Equal("hello", await text);
    }

    private static void AssertGenericTaskSignature(MethodInfo method)
    {
        var parameter = Assert.Single(method.GetGenericArguments());
        Assert.True(parameter.IsGenericMethodParameter);
        Assert.Equal(method, parameter.DeclaringMethod);
        Assert.Equal(parameter, method.GetParameters()[0].ParameterType);
        Assert.Equal(typeof(Task<>).MakeGenericType(parameter), method.ReturnType);
    }

    [Fact]
    public async Task DotNet_GenericValueTask_ReturnsValueAfterSuspension()
    {
        using var loaded = Emit("""
            import System.Threading.Tasks.*

            async func Compute(ready: Task) -> ValueTask<int> {
                await ready
                return 42
            }
            """);
        var gate = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);
        var task = Assert.IsType<ValueTask<int>>(GetMethod(loaded, "Compute").Invoke(null, [gate.Task]));
        Assert.False(task.IsCompleted);
        gate.SetResult();
        Assert.Equal(42, await task);
    }

    [Fact]
    public async Task DotNet_NonGenericValueTask_CompletesAfterSuspension()
    {
        using var loaded = Emit("""
            import System.Threading.Tasks.*

            async func Compute(ready: Task) -> ValueTask {
                await ready
            }
            """);
        var gate = new TaskCompletionSource(TaskCreationOptions.RunContinuationsAsynchronously);
        var task = Assert.IsType<ValueTask>(GetMethod(loaded, "Compute").Invoke(null, [gate.Task]));
        Assert.False(task.IsCompleted);
        gate.SetResult();
        await task;
    }

    [Fact]
    public void ResultTryGetValueCall_UsesClosedCaseOutType()
    {
        var (resultReference, path) = CreateResultReference();
        try
        {
            var compilation = Compilation.Create(
                    "runtime_resolver_result_trygetok",
                    new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
                .AddReferences([.. TestMetadataReferences.Default, resultReference]);

            var resultDefinition = Assert.IsAssignableFrom<NamedTypeSymbol>(
                compilation.GetTypeByMetadataName("System.Result`2"));
            var intType = compilation.GetSpecialType(SpecialType.System_Int32);
            var exceptionType = Assert.IsAssignableFrom<NamedTypeSymbol>(
                compilation.GetTypeByMetadataName("System.Exception"));
            var constructedResult = Assert.IsAssignableFrom<NamedTypeSymbol>(
                resultDefinition.Construct(intType, exceptionType));
            var resultUnion = Assert.IsAssignableFrom<UnionSymbol>(constructedResult.TryGetUnion());
            var okCase = Assert.IsAssignableFrom<NamedTypeSymbol>(resultUnion.Variants.Single(c => c.Name == "Ok"));
            var tryGetOkSymbol = Assert.Single(
                constructedResult
                    .GetMembers("TryGetValue")
                    .OfType<MethodSymbol>()
                    .Where(method =>
                        method.Parameters.Length == 1 &&
                        method.Parameters[0].RefKind == RefKind.Out &&
                        SymbolEqualityComparer.Default.Equals(
                            method.Parameters[0].GetByRefElementType().GetNonNullableType(),
                            okCase.GetNonNullableType())));

            var codeGenerator = new CodeGenerator(compilation)
            {
                ILBuilderFactory = ReflectionEmitILBuilderFactory.Instance
            };

            var tryGetOk = codeGenerator.RuntimeSymbolResolver.GetMethodInfo(tryGetOkSymbol);
            Assert.False(tryGetOk.ContainsGenericParameters);

            var outParameter = Assert.Single(tryGetOk.GetParameters());
            Assert.True(outParameter.ParameterType.IsByRef);

            var outElementType = outParameter.ParameterType.GetElementType();
            Assert.NotNull(outElementType);
            Assert.False(outElementType!.ContainsGenericParameters);
            Assert.Contains("Ok", outElementType.FullName ?? outElementType.Name, StringComparison.Ordinal);
        }
        finally
        {
            if (File.Exists(path))
                File.Delete(path);
        }
    }

    [Fact]
    public async Task DotNet_AwaitNestedGenericTask_PreservesDictionaryIdentity()
    {
        using var loaded = Emit("""
            import System.Collections.Generic.*
            import System.Threading.Tasks.*

            async func Compute(values: Task<Dictionary<string, int>>) -> Task<Dictionary<string, int>> {
                return await values
            }
            """);
        var gate = new TaskCompletionSource<Dictionary<string, int>>(TaskCreationOptions.RunContinuationsAsynchronously);
        var task = Assert.IsAssignableFrom<Task<Dictionary<string, int>>>(GetMethod(loaded, "Compute").Invoke(null, [gate.Task]));
        Assert.False(task.IsCompleted);
        var values = new Dictionary<string, int> { ["value"] = 42 };
        gate.SetResult(values);
        Assert.Same(values, await task);
    }

    [Fact]
    public void DotNet_JsonSerializerCalls_ReadElementAndWriteToProvidedWriter()
    {
        using var loaded = EmitJson("""
            import System.Text.Json.*

            func Test(element: JsonElement, writer: Utf8JsonWriter, options: JsonSerializerOptions) -> unit {
                let value = JsonSerializer.Deserialize<int>(element, options)
                JsonSerializer.Serialize<int>(writer, value, options)
            }
            """, ["JsonElement", "JsonSerializerOptions"], ["Utf8JsonWriter", "Int32", "JsonSerializerOptions"]);
        using var input = JsonDocument.Parse("\"42\"");
        using var output = new MemoryStream();
        var options = new JsonSerializerOptions { NumberHandling = JsonNumberHandling.AllowReadingFromString };
        using (var writer = new Utf8JsonWriter(output))
            GetMethod(loaded, "Test").Invoke(null, [input.RootElement, writer, options]);

        Assert.Equal("42", Encoding.UTF8.GetString(output.ToArray()));
    }

    [Fact]
    public void DotNet_JsonSerializerDeserialize_ReadsNestedJsonElementWithOptions()
    {
        using var loaded = EmitJson("""
            import System.Text.Json.*

            func Test(root: JsonElement, options: JsonSerializerOptions) -> int {
                return JsonSerializer.Deserialize<int>(root.GetProperty("value"), options)
            }
            """, ["JsonElement", "JsonSerializerOptions"]);
        using var input = JsonDocument.Parse("""{"value":"37"}""");
        var options = new JsonSerializerOptions { NumberHandling = JsonNumberHandling.AllowReadingFromString };
        Assert.Equal(37, GetMethod(loaded, "Test").Invoke(null, [input.RootElement, options]));
    }

    [Fact]
    public void DotNet_JsonSerializerSerialize_UsesSourceTypeAndProvidedOptions()
    {
        using var loaded = EmitJson("""
            import System.Text.Json.*

            class Window {
                public val Width: int => 42
            }

            func Test(window: Window, options: JsonSerializerOptions) -> string {
                return JsonSerializer.Serialize(window, options)
            }
            """, ["Window", "JsonSerializerOptions"]);
        var test = GetMethod(loaded, "Test");
        var window = Activator.CreateInstance(test.GetParameters()[0].ParameterType);
        var options = new JsonSerializerOptions { PropertyNamingPolicy = JsonNamingPolicy.CamelCase };
        Assert.Equal("""{"width":42}""", test.Invoke(null, [window, options]));
    }

    private static MethodInfo GetMethod(TestAssemblyLoader.LoadedAssembly loaded, string name)
        => Assert.Single(loaded.Assembly.GetTypes()
            .SelectMany(type => type.GetMethods(BindingFlags.Static | BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.DeclaredOnly))
            .Where(method => method.Name == name));

    private static TestAssemblyLoader.LoadedAssembly EmitJson(string source, params string[][] parameterTypes)
        => Emit(source, (compilation, tree) =>
        {
            var model = compilation.GetSemanticModel(tree);
            var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
                .Where(call => call.Expression.ToString().StartsWith("JsonSerializer.", StringComparison.Ordinal))
                .ToArray();
            Assert.Equal(parameterTypes.Length, calls.Length);
            for (var index = 0; index < calls.Length; index++)
            {
                var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(calls[index]).Symbol);
                Assert.Equal("JsonSerializer", method.ContainingType!.Name);
                Assert.Equal(parameterTypes[index], method.Parameters.Select(parameter => parameter.Type.GetNonNullableType().Name));
            }
        });

    private static TestAssemblyLoader.LoadedAssembly Emit(string source, Action<Compilation, SyntaxTree>? check = null)
    {
        var tree = SyntaxTree.ParseText(source);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create(
            "runtime_resolver",
            [tree],
            references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        check?.Invoke(compilation, tree);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        return TestAssemblyLoader.LoadFromStream(stream, references);
    }

    private static (MetadataReference Reference, string Path) CreateResultReference()
    {
        var resultTree = SyntaxTree.ParseText(
            """
namespace System

public union Result<T, E> {
    case Ok(value: T)
    case Error(error: E)
}
""");
        var compilation = Compilation.Create(
            "result-runtime-resolver-fixture",
            [resultTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        using var stream = new MemoryStream();
        var emitResult = compilation.Emit(stream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        var path = Path.Combine(Path.GetTempPath(), $"result-runtime-resolver-{Guid.NewGuid():N}.dll");
        File.WriteAllBytes(path, stream.ToArray());
        return (MetadataReference.CreateFromFile(path), path);
    }
}
