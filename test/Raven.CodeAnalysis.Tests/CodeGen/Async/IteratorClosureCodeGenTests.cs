using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen.Async;

[Trait("Target", "DotNet")]
public class IteratorClosureCodeGenTests
{
    [Theory]
    [InlineData("")]
    [InlineData("-> IEnumerable<int>")]
    public void DestructuredIteratorLambdaYieldsEachValueOnce(string returnType)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*

            class Probe {
                static func Values() -> IEnumerable<int> {
                    let produce = func ((first, second): (int, int)) {{returnType}} => {
                        yield first
                        yield second
                    }
                    return produce((4, 6))
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("IteratorLambdaParameters", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Values")!;
        var values = Assert.IsAssignableFrom<IEnumerable<int>>(method.Invoke(null, null));
        Assert.Equal(new[] { 4, 6 }, values);
    }

    [Fact]
    public void DotNetIteratorCallsVirtualBaseMembersOnTheOriginalReceiver()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*

            open class Parent {
                private var saved: int = 0

                virtual var Value: int {
                    get => saved
                    set { saved = value }
                }

                virtual func Values(offset: int) -> IEnumerable<int> {
                    yield offset + 1
                }
            }

            class Child : Parent {
                override var Value: int {
                    get => 99
                    set { }
                }

                override func Values(offset: int) -> IEnumerable<int> {
                    base.Value = offset
                    yield base.Value
                    for value in base.Values(offset) {
                        yield value
                    }
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("IteratorBase", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var child = loaded.Assembly.GetType("Child")!;
        var values = (IEnumerable<int>)child.GetMethod("Values")!.Invoke(Activator.CreateInstance(child), [40])!;
        Assert.Equal(new[] { 40, 41 }, values.Take(3));

        // Direct virtual base dispatch is verifiable only on the derived receiver.
        var helpers = child.GetMethods(BindingFlags.Instance | BindingFlags.NonPublic | BindingFlags.DeclaredOnly);
        Assert.Contains(helpers, method => method.IsPrivate && !method.IsVirtual &&
            method.IsDefined(typeof(CompilerGeneratedAttribute)) && method.ReturnType == typeof(IEnumerable<int>) &&
            method.GetParameters() is [{ ParameterType: var parameter }] && parameter == typeof(int));
    }

    [Fact]
    public void DotNetIteratorForwardsGenericBaseMethodWithItsOwnTypeParameter()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*

            open class Parent {
                virtual func Read<T>(item: T) -> T => item
            }

            class Child : Parent {
                func Items<T>(item: T) -> IEnumerable<T> {
                    yield base.Read<T>(item)
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("GenericIteratorBase", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var child = loaded.Assembly.GetType("Child")!;
        var instance = Activator.CreateInstance(child);
        var items = child.GetMethod("Items")!;
        Assert.Equal(42, Assert.Single((IEnumerable<int>)items.MakeGenericMethod(typeof(int)).Invoke(instance, [42])!));
        Assert.Equal("word", Assert.Single((IEnumerable<string>)items.MakeGenericMethod(typeof(string)).Invoke(instance, ["word"])!));
    }

    [Theory]
    [InlineData("", "offset", "")]
    [InlineData("var local = offset", "local", "local += 1")]
    public void IteratorLambdaReadsOuterVariableAcrossSuspension(string setup, string capture, string update)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            import System.Collections.Generic.*

            class Probe {
                static func Values(offset: int) -> IEnumerable<int> {
                    {{setup}}
                    let produce: Func<IEnumerable<int>> = func () -> IEnumerable<int> {
                        yield {{capture}}
                        yield {{capture}} + 1
                    }
                    let result = produce()
                    {{update}}
                    return result
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("IteratorLambdaCapture", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Values")!;
        var values = (IEnumerable<int>)method.Invoke(null, [41])!;
        var first = update.Length == 0 ? 41 : 42;
        Assert.Equal(new[] { first, first + 1 }, values);
    }

    [Theory]
    [InlineData("let text: string = value else { return }; yield text; yield text")]
    [InlineData("if let text: string = value { yield text; yield text }")]
    [InlineData("let input: string = value else { return }; let (text, number) = (input, 1); yield text; yield text")]
    [InlineData("let input: string = value else { return }; let text: string? = if input.Length == 0 then null else input; yield text ?? \"\"; yield text ?? \"\"")]
    public void IteratorPatternCaptureSurvivesSuspension(string body)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*

            class Probe {
                static func Values(value: object) -> IEnumerable<string> {
                    {{body}}
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("IteratorPattern", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Values")!;
        IEnumerable<string> Values(object value) => (IEnumerable<string>)method.Invoke(null, [value])!;
        Assert.Empty(Values(42));
        Assert.Equal(new[] { "abc", "abc" }, Values("abc"));
    }

    [Theory]
    [InlineData("yield value; yield Read()", "7,8")]
    [InlineData("yield self.value; yield self.Read()", "7,8")]
    [InlineData("value += 1; yield value; yield Read()", "8,9")]
    public void InstanceIteratorUsesOriginalReceiver(string body, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*
            public class Probe {
                private var value: int = 7
                private func Read() -> int => value + 1
                func Values() -> IEnumerable<int> {
                    {{body}}
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("IteratorReceiver", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var type = loaded.Assembly.GetType("Probe")!;
        var instance = Activator.CreateInstance(type);
        var values = (IEnumerable<int>)type.GetMethod("Values")!.Invoke(instance, null)!;
        Assert.Equal(expected, string.Join(",", values.ToArray()));
    }

    [Theory]
    [InlineData("for item in [1, 2] { let read = () => item; yield read() }", "1,2")]
    [InlineData("var value = 1; let read = () => value; yield read(); value = 2; yield read()", "1,2")]
    [InlineData("let read = () => start + 1; yield read(); yield start", "11,10")]
    [InlineData("var value = 1; let update = () => { value += 1; return value }; yield update(); yield value; yield update()", "2,2,3")]
    public void IteratorAndCallbacksShareCaptureStorage(string body, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.*
            import System.Collections.Generic.*
            public class Probe {
                static func Values(start: int) -> IEnumerable<int> {
                    {{body}}
                }
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("IteratorCapture", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var values = (IEnumerable<int>)loaded.Assembly.GetType("Probe")!.GetMethod("Values")!.Invoke(null, [10])!;
        Assert.Equal(expected, string.Join(",", values.ToArray()));
    }
}
