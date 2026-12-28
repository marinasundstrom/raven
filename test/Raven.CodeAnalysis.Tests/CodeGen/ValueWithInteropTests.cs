using System.Runtime.Loader;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ValueWithInteropTests
{
    [Theory]
    [InlineData("func Update(number: int) -> Item => Item(number + 10)", 12)]
    [InlineData("func With(number: int) -> Item => Item(number + 20)", 22)]
    [InlineData("func WithNumber(number: int) -> Item => Item(number + 30)", 32)]
    [InlineData("func Update(number: int) -> Item => Item(number + 10)\n    func WithNumber(number: int) -> Item => Item(number + 30)", 12)]
    [InlineData("func Update(Number: int) -> Item => Item(Number + 10)", 12)]
    [InlineData("private val Hidden: int => 7\n    func Update(number: int, hidden: int) -> Item => Item(number + hidden + 10)\n    func Clone() -> Item => Item(Number)", 2)]
    [InlineData("var Hidden: int { private get; set; }\n    func Update(number: int, hidden: int) -> Item => Item(number + hidden + 10)\n    func Clone() -> Item => Item(Number)", 2)]
    [InlineData("func Update<T>(number: int) -> Item => Item(number + 10)\n    func Clone() -> Item => Item(Number)", 2)]
    [InlineData("func Clone<T>() -> Item => Item(Number + 10)\n    init(other: Item) : self(other.Number) { }", 2)]
    [InlineData("func Clone() -> Item => Item(Number)", 2)]
    [InlineData("init(other: Item) : self(other.Number) { }", 2)]
    public void DotNet_WithConventionUsesFirstApplicableStrategy(string members, int expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            public class Item(var Number: int) {
                {{members}}
            }
            public class Probe {
                static func Run() -> int {
                    let original = Item(1)
                    let changed = original with { Number = 2 }
                    return original.Number * 100 + changed.Number
                }
            }
            """);
        var compilation = Compilation.Create("WithConventions", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(100 + expected, loaded.Assembly.GetType("Probe", true)!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact]
    public void DotNet_ImportedWithUsesReplacementAndPreservesOmittedMember()
    {
        var references = TestMetadataReferences.Default;
        var producer = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("WithProducer",
            [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText("""
                public sealed class Item(int number, int tag)
                {
                    public int Number { get; } = number;
                    public int Tag { get; } = tag;
                    public Item With(int tag, int number) => new(number + 10, tag);
                }
                """)],
            references.OfType<PortableExecutableReference>()
                .Select(reference => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(reference.FilePath!)),
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        using var producerImage = new MemoryStream();
        var result = producer.Emit(producerImage);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var consumer = Compilation.Create("WithConsumer", [SyntaxTree.ParseText("""
            public static class Probe {
                static func Run() -> int {
                    let original = Item(1, 7)
                    let changed = original with { Number = 2 }
                    let both = original with { Number = 3, Tag = 9 }
                    return (changed.Number * 10 + changed.Tag) * 1000 + both.Number * 10 + both.Tag
                }
            }
            """)], [.. references, MetadataReference.CreateFromImage(producerImage.ToArray())],
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = consumer.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(producerImage, references);
        image.Position = 0;
        var assembly = AssemblyLoadContext.GetLoadContext(loaded.Assembly)!.LoadFromStream(image);
        Assert.Equal(127139, assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Theory]
    [InlineData(true, "")]
    [InlineData(false, "")]
    [InlineData(true, "record")]
    [InlineData(true, "readonly record")]
    [InlineData(false, "record")]
    [InlineData(false, "readonly record")]
    public void ImportedStructUpdatesCopyTheValue(bool ravenProducer, string modifiers)
    {
        var paths = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0")).ToArray();
        using var producerImage = new MemoryStream();
        var references = paths.Select(path => MetadataReference.CreateFromFile(path)).ToArray();
        if (ravenProducer)
        {
            var producer = Compilation.Create("ValueProducer",
                [SyntaxTree.ParseText(modifiers.Length == 0
                    ? "public struct Item(var Number: int, val Tag: string)"
                    : $"public {modifiers} struct Item(Number: int, Tag: string)")], references,
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            var result = producer.Emit(producerImage);
            Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        }
        else
        {
            var producer = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("ValueProducer",
                [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText(modifiers.Length == 0
                    ? "public struct Item(int number, string tag) { public int Number { get; set; } = number; public string Tag { get; } = tag; }"
                    : $"public {modifiers} struct Item(int Number, string Tag) {{ public Item(Item value) : this(value.Number, value.Tag) {{ throw new System.Exception(\"with must not call a copy constructor\"); }} }}")],
                paths.Select(path => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(path)),
                new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
            var result = producer.Emit(producerImage);
            Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        }

        var consumer = Compilation.Create("ValueConsumer", [SyntaxTree.ParseText("""
            public static class Probe {
                private static field calls: int = 0
                private static func Get(value: Item) -> Item {
                    calls += 1
                    return value
                }
                static func Run() -> bool {
                    let original = Item(1, "kept")
                    let changed = Get(original) with { Number = 2 }
                    let empty = original with { }
                    return original.Number == 1 && changed.Number == 2 && changed.Tag == "kept" &&
                        empty.Number == 1 && empty.Tag == "kept" && calls == 1
                }
            }
            """)], [.. references, MetadataReference.CreateFromImage(producerImage.ToArray())],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var consumerImage = new MemoryStream();
        var emitted = consumer.Emit(consumerImage);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        if (modifiers.Contains("record") && (ravenProducer || modifiers.Contains("readonly")))
        {
            using var metadata = Mono.Cecil.AssemblyDefinition.ReadAssembly(new MemoryStream(consumerImage.ToArray()));
            var setter = Assert.Single(metadata.MainModule.GetMemberReferences().OfType<Mono.Cecil.MethodReference>(), method => method.Name == "set_Number");
            var modifier = Assert.IsType<Mono.Cecil.RequiredModifierType>(setter.ReturnType);
            Assert.Equal("System.Runtime.CompilerServices.IsExternalInit", modifier.ModifierType.FullName);
        }
        using var loaded = TestAssemblyLoader.LoadFromStream(producerImage, references);
        consumerImage.Position = 0;
        var consumerAssembly = AssemblyLoadContext.GetLoadContext(loaded.Assembly)!.LoadFromStream(consumerImage);
        Assert.Equal(true, consumerAssembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
