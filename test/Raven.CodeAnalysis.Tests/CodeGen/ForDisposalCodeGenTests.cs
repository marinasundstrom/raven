using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ForDisposalCodeGenTests
{
    [Theory]
    [InlineData("class", "for item in Items() { }", false, 1)]
    [InlineData("struct", "for item in Items() { }", false, 1)]
    [InlineData("class", "for item in Items() { break }", false, 1)]
    [InlineData("struct", "for item in Items() { break }", false, 1)]
    [InlineData("class", "for item in Items() { continue }", false, 1)]
    [InlineData("struct", "for item in Items() { continue }", false, 1)]
    [InlineData("class", "for item in Items() { return 7 }", false, 1)]
    [InlineData("struct", "for item in Items() { return 7 }", false, 1)]
    [InlineData("class", "for item in Items() { throw Exception() }", true, 1)]
    [InlineData("struct", "for item in Items() { throw Exception() }", true, 1)]
    [InlineData("class", "outer: for item in Items() { for inner in Items() { break outer } }", false, 2)]
    [InlineData("struct", "outer: for item in Items() { for inner in Items() { continue outer } }", false, 3)]
    [InlineData("class", "ThrowOnAdvance = true; for item in Items() { }", true, 1)]
    [InlineData("struct", "ThrowOnAdvance = true; for item in Items() { }", true, 1)]
    [InlineData("class", "ThrowOnCurrent = true; for item in Items() { }", true, 1)]
    [InlineData("struct", "ThrowOnCurrent = true; for item in Items() { }", true, 1)]
    [InlineData("class", "ThrowOnAcquire = true; for item in Items() { }", true, 0)]
    [InlineData("struct", "ThrowOnAcquire = true; for item in Items() { }", true, 0)]
    [InlineData("class", "for item in Items() { goto done }\ndone: return 7", false, 1)]
    [InlineData("struct", "for item in Items() { goto done }\ndone: return 7", false, 1)]
    public void DotNetEnumeratorIsDisposedOnLoopExit(string kind, string body, bool throws, int expected)
    {
        var source = $$"""
            import System.*
            public class Items {
                func GetEnumerator() -> Cursor {
                    if Probe.ThrowOnAcquire { throw Exception() }
                    return Cursor()
                }
            }
            public {{kind}} Cursor : IDisposable {
                private var index: int = 0
                func MoveNext() -> bool {
                    if Probe.ThrowOnAdvance { throw Exception() }
                    index = index + 1
                    return index <= 2
                }
                val Current: int {
                    get {
                        if Probe.ThrowOnCurrent { throw Exception() }
                        return index
                    }
                }
                func Dispose() { Probe.Disposals = Probe.Disposals + 1 }
            }
            public static class Probe {
                static var Disposals: int = 0
                static var ThrowOnAdvance: bool = false
                static var ThrowOnCurrent: bool = false
                static var ThrowOnAcquire: bool = false
                static func ReadDisposals() -> int => Disposals
                static func Run() -> int {
                    {{body}}
                    return 7
                }
            }
            """;
        var compilation = Compilation.Create("ForDisposal", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.DefaultWithRavenCore, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        var probe = Assembly.Load(image.ToArray()).GetType("Probe")!;
        if (throws)
        {
            var exception = Assert.Throws<TargetInvocationException>(() => probe.GetMethod("Run")!.Invoke(null, null));
            Assert.IsType<Exception>(exception.InnerException);
        }
        else
            Assert.Equal(7, probe.GetMethod("Run")!.Invoke(null, null));
        Assert.Equal(expected, probe.GetMethod("ReadDisposals")!.Invoke(null, null));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetReferenceEnumeratorChecksRuntimeDisposability(bool disposable)
    {
        var source = $$"""
            import System.*
            public open class Cursor {
                func MoveNext() -> bool => true
                val Current: int => 1
            }
            public class ResourceCursor : Cursor, IDisposable {
                func Dispose() { Probe.Disposals = Probe.Disposals + 1 }
            }
            public class Items {
                func GetEnumerator() -> Cursor => {{(disposable ? "ResourceCursor()" : "Cursor()")}}
            }
            public static class Probe {
                static var Disposals: int = 0
                static func Run() -> int {
                    for item in Items() { break }
                    return Disposals
                }
            }
            """;
        var compilation = Compilation.Create("ForRuntimeDisposal", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.DefaultWithRavenCore, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        var probe = Assembly.Load(image.ToArray()).GetType("Probe")!;
        Assert.Equal(disposable ? 1 : 0, probe.GetMethod("Run")!.Invoke(null, null));
    }

}
