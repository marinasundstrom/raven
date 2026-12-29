using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests.Utilities;

using Xunit.Abstractions;

using Cursor = System.Collections.Generic.List<int>.Enumerator;

namespace Raven.CodeAnalysis.Tests;

public sealed class GenericReferenceEmissionTests(ITestOutputHelper output)
{
    private readonly ITestOutputHelper _output = output;

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(OptimizationLevel.Debug)]
    [InlineData(OptimizationLevel.Release)]
    public void GenericNullResultsPreserveTheirTargetTypeAndBlockEffects(OptimizationLevel optimization)
    {
        var tree = SyntaxTree.ParseText("""
            open class Node {}
            static class Entry {
                static var Calls: int = 0

                static func Missing<T>() -> T where T: Node => null!

                static func Choose<T>(missing: bool, value: T) -> T? where T: class {
                    return if missing {
                        Calls += 1
                        null
                    } else {
                        value
                    }
                }
            }
            """);
        var compilation = Compilation.Create("GenericNullResults", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            var entry = loaded.Assembly.GetType("Entry")!;
            var node = loaded.Assembly.GetType("Node")!;
            Assert.Null(entry.GetMethod("Missing")!.MakeGenericMethod(node).Invoke(null, null));
            var choose = entry.GetMethod("Choose")!.MakeGenericMethod(typeof(string))
                .CreateDelegate<Func<bool, string, string?>>();
            Assert.Equal("kept", choose(false, "kept"));
            Assert.Null(choose(true, "ignored"));
            Assert.Equal(1, entry.GetProperty("Calls")!.GetValue(null));

            if (IlVerifyTestHelper.TryResolve(_output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Generic null results failed IL verification.");
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(OptimizationLevel.Debug)]
    [InlineData(OptimizationLevel.Release)]
    public void GenericDeclarationCaptureChecksObjectBeforeStoring(OptimizationLevel optimization)
    {
        var tree = SyntaxTree.ParseText("""
            public static class Entry {
                public static func Pick<T>(value: object?, fallback: T) -> T where T: class {
                    let candidate: T = value else {
                        return fallback
                    }
                    return candidate
                }
            }
            """);
        var compilation = Compilation.Create("GenericDeclarationCapture", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            var pick = loaded.Assembly.GetType("Entry")!.GetMethod("Pick")!.MakeGenericMethod(typeof(string))
                .CreateDelegate<Func<object?, string, string>>();
            Assert.Equal("value", pick("value", "fallback"));
            Assert.Equal("fallback", pick(42, "fallback"));
            Assert.Equal("fallback", pick(null, "fallback"));

            if (IlVerifyTestHelper.TryResolve(_output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Generic declaration capture failed IL verification.");
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(OptimizationLevel.Debug)]
    [InlineData(OptimizationLevel.Release)]
    public void SafeCastToConstrainedTypeCoalescesWithLazyGenericResult(OptimizationLevel optimization)
    {
        var tree = SyntaxTree.ParseText("""
            public static class Entry {
                public static func Pick<T>(value: System.Exception?, fallback: System.Func<T>) -> T where T: System.Exception {
                    return value as T ?? fallback()
                }

                public static func First<T>(value: T?, fallback: T) -> T where T: class {
                    return value ?? fallback
                }
            }
            """);
        var compilation = Compilation.Create("GenericCastFallback", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        var path = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");
        try
        {
            using (var stream = File.Create(path))
            {
                var result = compilation.Emit(stream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            using var image = File.OpenRead(path);
            using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
            var pick = loaded.Assembly.GetType("Entry")!.GetMethod("Pick")!.MakeGenericMethod(typeof(FormatException))
                .CreateDelegate<Func<Exception?, Func<FormatException>, FormatException>>();
            var match = new FormatException();
            var fallback = new FormatException();
            Assert.Same(match, pick(match, () => throw new InvalidOperationException()));
            Assert.Same(fallback, pick(new Exception(), () => fallback));
            Assert.Same(fallback, pick(null, () => fallback));

            var first = loaded.Assembly.GetType("Entry")!.GetMethod("First")!.MakeGenericMethod(typeof(string))
                .CreateDelegate<Func<string?, string, string>>();
            Assert.Equal("value", first("value", "fallback"));
            Assert.Equal("fallback", first(null, "fallback"));

            if (IlVerifyTestHelper.TryResolve(_output))
                Assert.True(IlVerifyRunner.Verify(null, path, compilation), "Generic safe cast failed IL verification.");
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(OptimizationLevel.Debug)]
    [InlineData(OptimizationLevel.Release)]
    public void ConstrainedInterfaceCallRespectsStructParameterStorage(OptimizationLevel optimization)
    {
        var tree = SyntaxTree.ParseText("""
            public static class Entry {
                public static func Advance<T>(ref cursor: T) -> bool where T: System.Collections.IEnumerator {
                    return cursor.MoveNext()
                }

                public static func Start<T>(initial: T, out cursor: T) -> bool where T: System.Collections.IEnumerator {
                    cursor = initial
                    return cursor.MoveNext()
                }

                public static func Peek<T>(in cursor: T) -> bool where T: System.Collections.IEnumerator {
                    return cursor.MoveNext()
                }
            }
            """);
        var compilation = Compilation.Create("GenericRefReceiver", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithOptimizationLevel(optimization));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var entry = loaded.Assembly.GetType("Entry")!;
        var values = new System.Collections.Generic.List<int> { 42, 17 };
        var cursor = values.GetEnumerator();
        var move = entry.GetMethod("Advance")!.MakeGenericMethod(cursor.GetType()).CreateDelegate<AdvanceCursor>();
        Assert.True(move(ref cursor));
        Assert.Equal(42, cursor.Current);
        Assert.True(move(ref cursor));
        Assert.Equal(17, cursor.Current);
        Assert.False(move(ref cursor));

        var start = entry.GetMethod("Start")!.MakeGenericMethod(cursor.GetType()).CreateDelegate<StartCursor>();
        Assert.True(start(values.GetEnumerator(), out cursor));
        Assert.Equal(42, cursor.Current);

        var peek = entry.GetMethod("Peek")!.MakeGenericMethod(cursor.GetType()).CreateDelegate<PeekCursor>();
        Assert.True(peek(in cursor));
        Assert.Equal(42, cursor.Current);
    }

    private delegate bool AdvanceCursor(ref Cursor cursor);
    private delegate bool StartCursor(Cursor initial, out Cursor cursor);
    private delegate bool PeekCursor(in Cursor cursor);

    [Fact]
    [Trait("Target", "DotNet")]
    public void SameMethodTypeArgumentOnDifferentSourceOwnersKeepsEachConstruction()
    {
        var tree = SyntaxTree.ParseText("""
            public struct Picker<T> {
                func Pick<U>(first: T, second: U) -> U {
                    return second
                }
            }

            public class Entry {
                static func Run() -> string {
                    let other = Picker<string>()
                    other.Pick("x", "first")
                    let picker = Picker<int>()
                    return picker.Pick(42, "picked")
                }
            }
            """);
        var compilation = Compilation.Create("ConstructedSourceMethod", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Entry")!.GetMethod("Run")!;
        Assert.Equal("picked", run.Invoke(null, null));
    }

    [Fact]
    public void RepeatedEmissionKeepsConstructedSourceAndImportedMembersInEachAssembly()
    {
        var compilation = Compilation.Create("RepeatedGenericEmission", [SyntaxTree.ParseText("""
            import System.Collections.Generic.*
            public class Box<T> {
                public field Stored: T
                public init(value: T) { Stored = value }
                public func Read() -> T { return Stored }
            }
            public class Entry {
                private static func Copy<U>(value: U) -> U { return value }
                public static func Wrap<T>(initial: T, value: T) -> List<Box<T>> {
                    let items = List<Box<T>>()
                    let copied = Copy<T>(System.Linq.Enumerable.First<T>(System.Linq.Enumerable.Repeat<T>(value, 1)))
                    let pair = System.ValueTuple<T>(copied)
                    let box = Box<T>(initial)
                    let named: (replacement: T, initial: T) = (pair.Item1, initial)
                    box.Stored = named.replacement
                    items.Add(Box<T>(box.Stored))
                    return items
                }
            }
            """)], TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        for (var emission = 0; emission < 2; emission++)
        {
            using var output = new MemoryStream();
            var result = compilation.Emit(output);
            Assert.True(result.Success, string.Join("\n", result.Diagnostics));
            using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
            var wrap = loaded.Assembly.GetType("Entry")!.GetMethod("Wrap")!.MakeGenericMethod(typeof(int));
            var values = Assert.IsAssignableFrom<System.Collections.IList>(wrap.Invoke(null, [1, 42 + emission]));
            var box = Assert.Single(values.Cast<object>());
            Assert.Same(loaded.Assembly, box.GetType().Assembly);
            Assert.Equal(42 + emission, box.GetType().GetMethod("Read")!.Invoke(box, null));
            Assert.Equal(typeof(int), Assert.Single(box.GetType().GetGenericArguments()));
        }
    }

    [Fact]
    public void GenericConstructor_WithWrongArity_ReportsDiagnostic()
    {
        var tree = SyntaxTree.ParseText("""
namespace Example
public class Box { }
public class Box<T> { }
public class Runner {
    static func Create() -> object { return Box<int, string>() }
}
""");
        var compilation = Compilation.Create("wrong-constructor-arity", [tree],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0305");
    }

    [Fact]
    public void ConstructedAlias_WithAdditionalTypeArguments_ReportsDiagnostic()
    {
        var tree = SyntaxTree.ParseText("""
alias IntList = System.Collections.Generic.List<int>
class Runner {
    static func Create() -> IntList { return IntList<string>() }
}
""");
        var compilation = Compilation.Create("invalid-constructed-alias", [tree],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0305");
    }

    [Fact]
    public void GenericStructFactory_ResolvesItsOwnConstructorAlongsideCaseContainer()
    {
        const string code = """
namespace Example
public static class Box {
    public struct Empty { }
}
public struct Box<T> {
    private field Stored: int
    init(value: Example.Box.Empty) { Stored = 42 }
    val Value: int { get => Stored }
    static func Create() -> Box<T> {
        return Box<T>(Example.Box.Empty())
    }
}
public class Runner {
    public static func Run() -> int {
        return Box<int>.Create().Value
    }
}
""";
        var compilation = Compilation.Create("generic-self-factory", [SyntaxTree.ParseText(code)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, TestMetadataReferences.Default);
        var run = loaded.Assembly.GetType("Example.Runner", throwOnError: true)!.GetMethod("Run")!;
        Assert.Equal(42, run.Invoke(null, null));
    }

    [Fact]
    public void NullableReferenceTypeParameterPattern_ExecutesAndPassesIlVerifyWhenToolAvailable()
    {
        const string code = """
class GenericReferenceRunner {
    static func PresentOrNull<T : class>(value: T?) -> T? {
        if let present: T = value {
            return present
        }

        return null
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create(
            "generic-reference-emission",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var assemblyPath = Path.Combine(Path.GetTempPath(), $"{Guid.NewGuid():N}.dll");

        try
        {
            using (var peStream = File.Create(assemblyPath))
            {
                var emitResult = compilation.Emit(peStream);
                Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));
            }

            if (IlVerifyTestHelper.TryResolve(_output))
            {
                Assert.True(
                    IlVerifyRunner.Verify(null, assemblyPath, compilation),
                    "IL verification failed for a nullable reference-constrained generic pattern.");
            }

            using var assemblyStream = File.OpenRead(assemblyPath);
            using var loaded = TestAssemblyLoader.LoadFromStream(assemblyStream, TestMetadataReferences.Default);
            var runner = loaded.Assembly.GetType("GenericReferenceRunner", throwOnError: true)!;
            var method = runner
                .GetMethod("PresentOrNull", BindingFlags.Public | BindingFlags.NonPublic | BindingFlags.Static)!
                .MakeGenericMethod(typeof(string));

            Assert.Equal("raven", method.Invoke(null, ["raven"]));
            Assert.Null(method.Invoke(null, [null]));
        }
        finally
        {
            if (File.Exists(assemblyPath))
                File.Delete(assemblyPath);
        }
    }
}
