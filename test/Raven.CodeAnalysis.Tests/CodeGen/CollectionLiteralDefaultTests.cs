using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class CollectionLiteralDefaultTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("let values = [1, 2]; values.Add(3); return values.Count", 3)]
    [InlineData("let values = [\"a\": 1]; values.Add(\"b\", 2); values[\"a\"] = 4; return values.Count + values[\"a\"]", 6)]
    [InlineData("let values: int[] = [1, 2]; return values.Length", 2)]
    [InlineData("let values: System.Collections.Immutable.ImmutableList<int> = [1, 2]; return values.Add(3).Count + values.Count", 5)]
    [InlineData("let source = [1, 2]; let values = [...source, 3]; values.Add(4); return source.Count + values.Count", 6)]
    public void DotNetDefaultAndContextualCollectionsPreserveBehavior(string body, int expected)
    {
        var method = CompileRun(body, "int");
        Assert.Equal(expected, method.Invoke(null, null));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("[1, 2]", typeof(List<int>))]
    [InlineData("[\"a\": 1]", typeof(Dictionary<string, int>))]
    public void DotNetInferredCollectionsExposeMutableConcreteTypes(string literal, Type expected)
    {
        var method = CompileRun($"let values = {literal}; return values", "object");
        Assert.Equal(expected, method.Invoke(null, null)!.GetType());
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetDictionaryLiteralRejectsDuplicateKeys()
    {
        var method = CompileRun("let values = [\"a\": 1, \"a\": 2]; return values.Count", "int");
        var error = Assert.Throws<TargetInvocationException>(() => method.Invoke(null, null));
        Assert.IsType<ArgumentException>(error.InnerException);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("![1, 2]")]
    [InlineData("![\"a\": 1]")]
    public void DotNetFormerMarkerUsesOrdinaryLogicalNotDiagnostics(string literal)
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ static func Run() -> object {{ return {literal} }} }}");
        Assert.Empty(tree.GetDiagnostics());
        Assert.Contains(tree.GetRoot().DescendantNodes(), node => node.Kind == SyntaxKind.LogicalNotExpression);
        var compilation = Create(tree, TargetPlatform.DotNet);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0023");
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("[1, 2]", "System.Collections.List`1")]
    [InlineData("[\"a\": 1]", "System.Collections.Map`2")]
    public void NeoClrMissingNativeProviderDoesNotSelectDotNetCollections(string literal, string provider)
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ static func Run() {{ let values = {literal} }} }}");
        var compilation = Create(tree, TargetPlatform.NeoCLR);
        // Host references intentionally omit native collections. This validates
        // target policy and binding diagnostics, not native runtime execution.
        Assert.Contains(compilation.GetSemanticModel(tree).GetDiagnostics(), diagnostic =>
            diagnostic.Severity == DiagnosticSeverity.Error && diagnostic.GetMessage().Contains(provider));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("init(comparer: int) {}", "func Add(key: K, value: V) {}")]
    [InlineData("private init() {}", "func Add(key: K, value: V) {}")]
    [InlineData("init() {}", "private func Add(key: K, value: V) {}")]
    public void NeoClrInferredProviderRequiresAccessibleConstructionAndInsertion(string constructor, string insertion)
    {
        var provider = SyntaxTree.ParseText($$"""
            module System.Collections
            public interface Map<K, V> {}
            public class HashMap<K, V> : Map<K, V> {
                {{constructor}}
                {{insertion}}
            }
            """);
        var consumer = SyntaxTree.ParseText("""
            class Probe {
                static func Run() {
                    let values = ["a": 1]
                }
            }
            """);
        Assert.Empty(provider.GetDiagnostics());
        Assert.Empty(consumer.GetDiagnostics());
        var compilation = Compilation.Create("MissingCollectionContract", [provider, consumer], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var literal = consumer.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();
        Assert.Contains(compilation.GetSemanticModel(consumer).GetDiagnostics(), diagnostic =>
            diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType &&
            diagnostic.Location.SourceSpan == literal.Span && diagnostic.GetMessage().Contains("HashMap"));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrDefaultsExposeProviderInterfaces()
    {
        // Controlled provider shapes verify binding policy only. The real native
        // HashMap comparer/construction policy remains separate integration work.
        var provider = SyntaxTree.ParseText("""
            module System.Collections
            public interface List<T> { val Count: int { get; } }
            public class ArrayList<T> : List<T> {
                init() {}
                func Add(value: T) {}
                val Count: int => 0
            }
            public interface Map<K, V> { val Count: int { get; } }
            public class HashMap<K, V> : Map<K, V> {
                init() {}
                func Add(key: K, value: V) {}
                val Count: int => 0
            }
            """);
        var consumer = SyntaxTree.ParseText("""
            class Probe {
                static func Run() -> int {
                    let values = [1, 2]
                    let keyed = ["a": 1]
                    return values.Count + keyed.Count
                }
            }
            """);
        var compilation = Compilation.Create("NativeCollectionContract", [provider, consumer], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var model = compilation.GetSemanticModel(consumer);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var types = consumer.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>()
            .Select(literal => Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(literal).Type)).ToArray();
        Assert.Equal(new[] { "List", "Map" }, types.Select(type => type.Name));
        Assert.All(types, type => Assert.Equal(TypeKind.Interface, type.TypeKind));
        Assert.True(SymbolEqualityComparer.Default.Equals(types[0].OriginalDefinition,
            compilation.GetTypeByMetadataName("System.Collections.List`1")));
        Assert.True(SymbolEqualityComparer.Default.Equals(types[1].OriginalDefinition,
            compilation.GetTypeByMetadataName("System.Collections.Map`2")));
    }

    private static MethodInfo CompileRun(string body, string result)
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ static func Run() -> {result} {{ {body} }} }}");
        var compilation = Create(tree, TargetPlatform.DotNet);
        using var output = new MemoryStream();
        var emitted = compilation.Emit(output);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        return Assembly.Load(output.ToArray()).GetType("Probe")!.GetMethod("Run")!;
    }

    private static Compilation Create(SyntaxTree tree, TargetPlatform target)
        => Compilation.Create("CollectionDefaults" + Guid.NewGuid().ToString("N"), [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
}
