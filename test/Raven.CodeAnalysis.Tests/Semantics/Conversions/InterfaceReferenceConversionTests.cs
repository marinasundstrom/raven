using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class InterfaceReferenceConversionTests
{
    private const string Source = """
        interface Left {}
        interface Right { val Value: string? { get; } }
        class Both(val Value: string?) : Left, Right {}
        class LeftOnly : Left {}
        class Probe {
            static func Read(value: Left) -> string {
                if value is Right { Value: { } result } { return result }
                return "missing"
            }
            static func Cast(value: Left) -> Right => (Right)value
            static func Run(kind: int) -> string {
                if kind == 0 { return Read(Both("found")) }
                if kind == 1 { return Read(Both(null)) }
                return Read(LeftOnly())
            }
        }
        """;

    [Fact, Trait("Target", "DotNet")]
    public void DotNetArrayInterfaceDowncastUsesRuntimeArrayIdentity()
    {
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Generic.*

            class Probe {
                static func Cast(values: IEnumerable<int>) -> int[]? => values as int[]
            }
            """);
        var compilation = Compilation.Create("ArrayDowncast", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var cast = loaded.Assembly.GetType("Probe")!.GetMethod("Cast")!;
        int[] values = [1, 2];
        Assert.Same(values, cast.Invoke(null, [values]));
        Assert.Null(cast.Invoke(null, [new List<int>(values)]));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetArrayDowncastRequiresImplementedInterface() => AssertArrayConversions(TargetPlatform.DotNet);

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrArrayDowncastRequiresImplementedInterface() => AssertArrayConversions(TargetPlatform.NeoCLR);

    private static void AssertArrayConversions(TargetPlatform target)
    {
        var compilation = CreateCompilation(target);
        var element = compilation.GetSpecialType(SpecialType.System_Int32);
        var array = compilation.CreateArrayTypeSymbol(element);
        var sequence = compilation.GetTypeByMetadataName("System.Collections.Generic.IEnumerable`1")!.Construct(element);
        Assert.True(compilation.ClassifyConversion(array, sequence, includeUserDefined: false).IsImplicit);
        var downcast = compilation.ClassifyConversion(sequence, array, includeUserDefined: false);
        Assert.True(downcast.Exists);
        Assert.True(downcast.IsReference);
        Assert.False(downcast.IsImplicit);
        Assert.False(compilation.ClassifyConversion(sequence, compilation.CreateArrayTypeSymbol(element, fixedLength: 2), includeUserDefined: false).Exists);
        Assert.False(compilation.ClassifyConversion(compilation.GetTypeByMetadataName("Left")!, array, includeUserDefined: false).Exists);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetUnrelatedInterfacesHaveExplicitReferenceConversions()
        => AssertConversions(TargetPlatform.DotNet);

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrUnrelatedInterfacesHaveExplicitReferenceConversions()
        // Host references exercise the shared conversion rules, not native execution.
        => AssertConversions(TargetPlatform.NeoCLR);

    private static void AssertConversions(TargetPlatform target)
    {
        var compilation = CreateCompilation(target);
        // Semantic-only neoCLR validation deliberately uses host references, without CLI emission.
        var model = compilation.GetSemanticModel(compilation.SyntaxTrees.Single());
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var left = compilation.GetTypeByMetadataName("Left")!;
        var right = compilation.GetTypeByMetadataName("Right")!;
        foreach (var (from, to) in new[] { (left, right), (right, left) })
        {
            var conversion = compilation.ClassifyConversion(from, to, includeUserDefined: false);
            Assert.True(conversion.Exists);
            Assert.True(conversion.IsReference);
            Assert.False(conversion.IsImplicit);
        }
        // A closed class without the interface still cannot acquire it at runtime.
        var closed = compilation.GetTypeByMetadataName("LeftOnly")!;
        Assert.False(compilation.ClassifyConversion(closed, right, includeUserDefined: false).Exists);
        Assert.False(compilation.ClassifyConversion(right, closed, includeUserDefined: false).Exists);
    }

    internal static Compilation CreateCompilation(TargetPlatform target)
        => Compilation.Create("InterfaceReferenceConversions", [SyntaxTree.ParseText(Source)],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
}
