using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class SameNamedMethodInvocationTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver.GetReferenceAssemblies(
        TargetFrameworkResolver.ResolveVersion("net11.0")).Select(path => MetadataReference.CreateFromFile(path)).ToArray();

    private static (Compilation Compilation, SyntaxTree Tree) Create(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        return (Compilation.Create("SameNamed" + Guid.NewGuid().ToString("N"), [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)), tree);
    }

    private static void NoErrors(Compilation compilation) => Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

    [Theory]
    [InlineData("val Payload: Payload? { get; } = null", false)]
    [InlineData("val Payload: Payload? { get; } = null", true)]
    [InlineData("field Payload: Payload? = null", false)]
    [InlineData("field Payload: Payload? = null", true)]
    public void StaticFactoryConstructsTypeDespiteInstanceMember(string member, bool diagnosticsFirst)
    {
        var (compilation, tree) = Create($$"""
            class Payload(val Value: int) {}
            class Factory {
                {{member}}
                static func Create() -> Payload => Payload(42)
                static func Invoke(Payload: (int) -> int) -> int => Payload(42)
            }
            """);
        if (diagnosticsFirst)
            NoErrors(compilation);

        var model = compilation.GetSemanticModel(tree);
        var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        var creation = Assert.IsAssignableFrom<Operations.ObjectCreationOperation>(model.GetOperation(calls[0]));
        Assert.Equal("Payload", creation.Constructor?.ContainingType?.Name);
        Assert.IsAssignableFrom<Operations.InvocationOperation>(model.GetOperation(calls[1]));
        NoErrors(compilation);

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var factory = loaded.Assembly.GetType("Factory")!;
        var value = factory.GetMethod("Create")!.Invoke(null, null)!;
        Assert.Equal(42, value.GetType().GetProperty("Value")!.GetValue(value));
        Assert.Equal(43, factory.GetMethod("Invoke")!.Invoke(null, [new Func<int, int>(x => x + 1)]));
    }

    [Fact]
    public void StaticCallsUseTypeMeaningBeforeAndAfterDiagnostics()
    {
        foreach (var isStatic in new[] { false, true })
            foreach (var diagnosticsFirst in new[] { false, true })
            {
                var (compilation, tree) = Create("import System.*\nrecord Holder(val Version: Version) { " +
                    (isStatic ? "static " : "") + "func Test() -> bool => Version.TryParse(\"1.2\", out let parsed) }");
                if (diagnosticsFirst) NoErrors(compilation);
                var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
                var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
                Assert.Equal("TryParse", method.Name);
                Assert.True(method.IsStatic);
                Assert.Equal("Version", method.ContainingType?.Name);
                NoErrors(compilation);
            }
    }

    [Fact]
    public void MixedOverloadsEvaluateOnlyTheSelectedInstanceReceiver()
    {
        var (compilation, tree) = Create("""
            class Color {
                static func Choose(value: int) -> int => 11
                func Choose(value: string) -> int => 22
            }
            class Probe {
                var Reads: int
                val Color: Color {
                    get { Reads += 1; return Color() }
                }
                func StaticPick() -> int => Color.Choose(1)
                func InstancePick() -> int => Color.Choose("x")
                static func StaticContext() -> int => Color.Choose(1)
            }
            """);
        var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
            .Where(call => call.Expression.ToString() == "Color.Choose").ToArray();
        Assert.Equal(3, calls.Length);
        Assert.Equal(new[] { true, false, true }, calls.Select(call =>
            Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol).IsStatic));
        var model = compilation.GetSemanticModel(tree);
        for (var pass = 0; pass < 2; pass++)
        {
            var operations = calls.Select(call => Assert.IsAssignableFrom<Operations.InvocationOperation>(model.GetOperation(call))).ToArray();
            Assert.Null(operations[0].Instance);
            Assert.NotNull(operations[1].Instance);
            Assert.Null(operations[2].Instance);
            NoErrors(compilation);
        }
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("; ", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var type = loaded.Assembly.GetType("Probe")!;
        var instance = Activator.CreateInstance(type);
        Assert.Equal(11, type.GetMethod("StaticPick")!.Invoke(instance, null));
        Assert.Equal(11, type.GetMethod("StaticContext")!.Invoke(null, null));
        Assert.Equal(0, type.GetProperty("Reads")!.GetValue(instance));
        Assert.Equal(22, type.GetMethod("InstancePick")!.Invoke(instance, null));
        Assert.Equal(1, type.GetProperty("Reads")!.GetValue(instance));
    }

    [Fact]
    public void NullableReferenceAnnotationDoesNotBlockStaticCalls()
    {
        var (compilation, _) = Create("import System.*\nclass Probe { static func Test(Version: Version?) -> bool => Version.TryParse(\"1.2\", out let parsed) }");
        NoErrors(compilation);
    }

    [Fact]
    public void UnrelatedValueTypeDoesNotBorrowAStaticTypeMeaning()
    {
        var (compilation, _) = Create("import System.*\nclass Probe { static func Test(Version: string) -> bool => Version.TryParse(\"1.2\", out let parsed) }");
        Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void SelectedInstanceOverloadRequiresAnInstancePropertyReceiver()
    {
        var (compilation, _) = Create("""
            class Color {
                static func Pick(value: int) -> int => 1
                func Pick(value: string) -> int => 2
            }
            record Probe(val Color: Color) {
                static func Test() -> int => Color.Pick("x")
            }
            """);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV2801");
    }

    [Fact]
    public void SelectedInstanceOverloadStillChecksNullableReceiver()
    {
        var (compilation, _) = Create("""
            class Color {
                static func Pick(value: int) -> int => 1
                func Pick(value: string) -> int => 2
            }
            class Probe {
                static func Test(Color: Color?) -> int => Color.Pick("x")
            }
            """);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0402");
    }

    [Fact]
    public void ExplicitGenericArgumentsArePreservedForSameNamedReceivers()
    {
        var (compilation, tree) = Create("""
            class Color {
                static func Convert<T>(value: object) -> T => (T)value
            }
            record Probe(val Color: Color) {
                func Test() -> int => Color.Convert<int>(42)
            }
            """);
        NoErrors(compilation);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
        Assert.Equal(SpecialType.System_Int32, method.ReturnType.SpecialType);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("; ", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var type = loaded.Assembly.GetType("Probe")!;
        var instance = Activator.CreateInstance(type, new object?[] { null });
        Assert.Equal(42, type.GetMethod("Test")!.Invoke(instance, null));
    }

    [Fact]
    public void ParameterAndLocalReceiversSupportInferredGenericStaticCalls()
    {
        var (compilation, _) = Create("""
            class Color {
                static func Echo<T>(value: T) -> T => value
            }
            class Probe {
                static func Parameter(Color: Color) -> int => Color.Echo(42)
                static func Local() -> int {
                    let Color: Color = Color()
                    return Color.Echo(42)
                }
            }
            """);
        NoErrors(compilation);
    }

    [Fact]
    public void InaccessibleStaticOverloadDoesNotHideAccessibleInstanceOverload()
    {
        var (compilation, tree) = Create("""
            class Color {
                private static func Pick(value: string) -> int => 1
                func Pick(value: object) -> int => 2
            }
            record Probe(val Color: Color) {
                func Test() -> int => Color.Pick("x")
            }
            """);
        NoErrors(compilation);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
        Assert.False(method.IsStatic);
        Assert.Equal(SpecialType.System_Object, method.Parameters[0].Type.SpecialType);
    }

    [Fact]
    public void StaticFieldReceiverCanSelectAnInstanceOverloadInStaticContext()
    {
        var (compilation, _) = Create("""
            namespace FieldCase
            class Color {
                static func Pick(value: int) -> int => 1
                func Pick(value: string) -> int => 2
            }
            class Probe {
                private static field Color: Color = FieldCase.Color()
                static func Test() -> int => Color.Pick("x")
            }
            """);
        NoErrors(compilation);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("; ", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(2, loaded.Assembly.GetType("FieldCase.Probe")!.GetMethod("Test")!.Invoke(null, null));
    }

    [Fact]
    public void SelectedStructInstanceMethodMutatesTheOriginalLocal()
    {
        var (compilation, _) = Create("""
            namespace StructCase
            struct Color(var Value: int) {
                static func Pick(value: int) -> int => 10
                func Pick(value: string) -> int {
                    Value += 1
                    return Value
                }
            }
            class Probe {
                static func Test() -> int {
                    var Color: Color = StructCase.Color(0)
                    Color.Pick(1)
                    Color.Pick("x")
                    return Color.Value
                }
            }
            """);
        NoErrors(compilation);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("; ", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(1, loaded.Assembly.GetType("StructCase.Probe")!.GetMethod("Test")!.Invoke(null, null));
    }
}

[Trait("Target", "NeoCLR")]
public sealed class NeoClrSameNamedMethodInvocationTests
{
    [Fact]
    public void NeoClrStaticFactoryConstructsTypeDespiteInstanceProperty()
    {
        var tree = SyntaxTree.ParseText("""
            class Payload(val Value: int) {}
            class Factory {
                val Payload: Payload? { get; } = null
                static func Create() -> Payload => Payload(42)
            }
            """);
        var compilation = Compilation.Create("NeoClrFactory", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        Assert.IsAssignableFrom<Operations.ObjectCreationOperation>(model.GetOperation(call));
    }

    [Fact]
    public void NeoClrMixedOverloadsPreserveStaticAndInstanceMeaningsWithHostReferences()
    {
        var tree = SyntaxTree.ParseText("""
            class Color {
                static func Pick(value: int) -> int => 1
                func Pick(value: string) -> int => 2
            }
            class Probe {
                static func StaticPick(Color: Color) -> int => Color.Pick(1)
                static func InstancePick(Color: Color) -> int => Color.Pick("x")
            }
            """);
        var compilation = Compilation.Create("NeoClrSameNamed", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        // Host references exercise shared binding, not native execution or persistence.
        var model = compilation.GetSemanticModel(tree);
        var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        var operations = calls.Select(call => Assert.IsAssignableFrom<Operations.InvocationOperation>(model.GetOperation(call))).ToArray();
        Assert.Equal(2, operations.Length);
        Assert.True(operations[0].TargetMethod.IsStatic);
        Assert.Null(operations[0].Instance);
        Assert.False(operations[1].TargetMethod.IsStatic);
        Assert.NotNull(operations[1].Instance);
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }
}
