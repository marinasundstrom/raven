using Mono.Cecil;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests;

public sealed class NeoClrProfileTests
{
    private const string MapSource = """
            namespace System.Collections {
                public interface Map<K, V> {}
                public interface MutableMap<K, V> : Map<K, V> {}
                public interface Iterable<T> {}
                public interface EqualityComparer<T> {}
                public class KeyValuePair<K, V>(key: K, value: V) {}
                public class ArrayList<T> : Iterable<T> {
                    func Add(value: T) {}
                }
                public class HashMap<K, V>(pairs: Iterable<KeyValuePair<K, V>>, comparer: EqualityComparer<K>) : MutableMap<K, V> {}
            }
            namespace System {
                public class StringComparer : Collections.EqualityComparer<string> {
                    static val Ordinal: StringComparer => StringComparer()
                }
            }
            """;

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData(true)]
    [InlineData(false)]
    public void NeoClrStringMapLiteralInfersReadOnlyMapWithCheckedConstructor(bool diagnosticsFirst)
    {
        var (model, literal) = CreateInferredMap("MapFixture", """["first": 10, "second": 11]""");
        if (diagnosticsFirst)
            _ = model.GetDiagnostics();

        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(literal).Type);
        Assert.Equal("System.Collections.Map`2", type.OriginalDefinition.ToFullyQualifiedMetadataName());
        Assert.Equal(SpecialType.System_String, type.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Int32, type.TypeArguments[1].SpecialType);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("OtherLibrary", "[\"first\": 10]")]
    [InlineData("MapFixture", "[1: 10]")]
    public void NeoClrInferredMapLiteralRequiresMatchingOwnerAndComparer(string owner, string entries)
    {
        var (model, literal) = CreateInferredMap(owner, entries);
        Assert.Contains(model.GetDiagnostics(), d => d.Id == "RAV1503" && d.Location.SourceSpan == literal.Span);
    }

    private static (SemanticModel Model, CollectionExpressionSyntax Literal) CreateInferredMap(string owner, string entries)
    {
        var source = SyntaxTree.ParseText($$"""
            class Example {
                func Read() {
                    let entries = {{entries}}
                }
            }
            """);
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary,
            runtimeIterationContract: new RuntimeIterationContract(owner, "System.Collections.Iterable`1", "System.Collections.Iterator`1"))
            .WithTargetPlatform(TargetPlatform.NeoCLR);
        var compilation = Compilation.Create("MapFixture", [SyntaxTree.ParseText(MapSource), source], TestMetadataReferences.Default, options);
        var literal = source.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();
        return (compilation.GetSemanticModel(source), literal);
    }

    [Theory]
    [InlineData(TargetPlatform.NeoCLR, "MapFixture", true)]
    [InlineData(TargetPlatform.NeoCLR, "OtherLibrary", false)]
    [InlineData(TargetPlatform.DotNet, "MapFixture", false)]
    [Trait("Target", "Shared")]
    public void StringMapLiteralRequiresSelectedCollectionOwner(TargetPlatform platform, string owner, bool expected)
    {
        var tree = SyntaxTree.ParseText(MapSource);
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary,
            runtimeIterationContract: new RuntimeIterationContract(owner, "System.Collections.Iterable`1", "System.Collections.Iterator`1"))
            .WithTargetPlatform(platform);
        var compilation = Compilation.Create("MapFixture", [tree], TestMetadataReferences.Default, options);
        var map = compilation.GetTypeByMetadataName("System.Collections.Map`2")!;
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var number = compilation.GetSpecialType(SpecialType.System_Int32);
        var binding = compilation.ResolveMapLiteral((NamedTypeSymbol)map.Construct(text, number));
        Assert.Equal(expected, binding is not null);
        if (binding is not null) Assert.Equal("Ordinal", binding.Comparer.Name);
        Assert.Null(compilation.ResolveMapLiteral((NamedTypeSymbol)map.Construct(number, text)));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("key: K, value: V", "key: K, value: K")]
    [InlineData("func Add(value: T)", "func Add(value: int)")]
    [InlineData("func Add(value: T)", "private func Add(value: T)")]
    [InlineData("Iterable<KeyValuePair<K, V>>", "Iterable<KeyValuePair<V, K>>")]
    [InlineData("comparer: EqualityComparer<K>", "comparer: EqualityComparer<V>")]
    [InlineData("static val Ordinal: StringComparer => StringComparer()", "static val Ordinal: int => 0")]
    public void NeoClrStringMapLiteralRejectsIncompatibleProviders(string original, string replacement)
    {
        Assert.Null(ResolveMutableMap(MapSource.Replace(original, replacement)));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrMutableStringMapLiteralSelectsTypedPairOverload()
    {
        var binding = ResolveMutableMap(MapSource.Replace("func Add(value: T)", "func Add(value: int) {}\nfunc Add(value: T)"));
        Assert.NotNull(binding);
        Assert.True(SymbolEqualityComparer.Default.Equals(binding.PairConstructor.ContainingType, binding.AddPair.Parameters.Single().Type));
    }

    private static MapLiteralBinding? ResolveMutableMap(string source)
    {
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary,
            runtimeIterationContract: new RuntimeIterationContract("MapFixture", "System.Collections.Iterable`1", "System.Collections.Iterator`1"))
            .WithTargetPlatform(TargetPlatform.NeoCLR);
        var compilation = Compilation.Create("MapFixture", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default, options);
        var map = compilation.GetTypeByMetadataName("System.Collections.MutableMap`2")!;
        return compilation.ResolveMapLiteral((NamedTypeSymbol)map.Construct(
            compilation.GetSpecialType(SpecialType.System_String), compilation.GetSpecialType(SpecialType.System_Int32)));
    }

    [Theory]
    [InlineData(TargetPlatform.DotNet)]
    [InlineData(TargetPlatform.NeoCLR)]
    [Trait("Target", "Shared")]
    public void ApplicationValueNameDoesNotEnableErasedExtraction(TargetPlatform target)
    {
        var tree = SyntaxTree.ParseText("namespace System.Runtime { public struct Value { } }");
        var options = target == TargetPlatform.NeoCLR
            ? CompilationOptions.NeoCLR.WithMetadataImportOptions(new MetadataImportOptions("System.Runtime"))
                .WithTargetCoreAssemblyName("System.Runtime")
            : CompilationOptions.DotNet;
        var compilation = Compilation.Create("Application", [tree], TestMetadataReferences.Default, options);
        var value = compilation.GetTypeByMetadataName("System.Runtime.Value")!;
        Assert.NotNull(value);
        Assert.False(compilation.ClassifyConversion(value,
            compilation.GetSpecialType(SpecialType.System_Int32)).Exists);
    }

    [Theory]
    [InlineData(TargetPlatform.NeoCLR, "NeoCLR.CoreProbe", true, "System.Char")]
    [InlineData(TargetPlatform.NeoCLR, "Application", true, "System.Character")]
    [InlineData(TargetPlatform.NeoCLR, "NeoCLR.CoreProbe", false, "System.Character")]
    [InlineData(TargetPlatform.DotNet, "NeoCLR.CoreProbe", true, "System.Character")]
    [Trait("Target", "Shared")]
    public void CliCharacterStorageRequiresTheSelectedNeoClrValueProvider(TargetPlatform target, string owner, bool valueType, string expected)
    {
        var options = target == TargetPlatform.NeoCLR ? CompilationOptions.NeoCLR : CompilationOptions.DotNet;
        Assert.Equal(expected, NeoClrCliCompatibility.GetSpecialTypeMetadataName(options, owner, valueType, "System.Character"));
    }

    [Fact]
    public void CharacterIdentityFollowsTheSelectedTarget()
    {
        Assert.Equal("System.Character", new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR)
            .GetSpecialTypeMetadataName(SpecialType.System_Char));
        Assert.Equal("System.Char", new DotNetRuntimeContract(CompilationOptions.DotNet)
            .GetSpecialTypeMetadataName(SpecialType.System_Char));
    }

    [Fact]
    public void NativeTargetDoesNotAcceptPreparsedCharAlias()
    {
        var tree = SyntaxTree.ParseText("let value: char = 'A'");
        var type = tree.GetRoot().DescendantNodes().OfType<PredefinedTypeSyntax>().Single();
        var native = Compilation.Create("NativeAlias", [tree], TestMetadataReferences.Default,
            CompilationOptions.NeoCLR.WithMetadataImportOptions(new MetadataImportOptions("System.Runtime"))
                .WithTargetCoreAssemblyName("System.Runtime"));
        Assert.Equal(TypeKind.Error, native.ResolvePredefinedType(type).TypeKind);
        var dotnet = Compilation.Create("DotNetAlias", [tree], TestMetadataReferences.Default, CompilationOptions.DotNet);
        Assert.Equal(SpecialType.System_Char, dotnet.ResolvePredefinedType(type).SpecialType);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("SourceTasks", true, true)]
    [InlineData("SourceTasks", true, false)]
    [InlineData("OtherTasks", false, true)]
    [InlineData("OtherTasks", false, false)]
    public void ExplicitAsyncProviderCanOwnSourceDeclarations(string provider, bool selected, bool metadataFirst)
    {
        var syntax = SyntaxTree.ParseText("""
            namespace System.Concurrency.Tasks {
                public class Task<T> { }
            }
            namespace System.Runtime.CompilerServices {
                public interface AsyncStateMachine { }
                public class AsyncTaskMethodBuilder<T> { }
            }
            """);
        var options = CompilationOptions.NeoCLR.WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
            .WithMetadataImportOptions(new MetadataImportOptions("System.Runtime").WithAsyncAssemblyName(provider));
        var compilation = Compilation.Create("SourceTasks", [syntax], TestMetadataReferences.Default, options);
        var contracts = new[]
        {
            (SpecialType.System_Threading_Tasks_Task_T, "System.Concurrency.Tasks.Task`1"),
            (SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T, "System.Runtime.CompilerServices.AsyncTaskMethodBuilder`1"),
            (SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine, "System.Runtime.CompilerServices.AsyncStateMachine")
        };
        foreach (var (special, name) in contracts)
        {
            var byName = metadataFirst ? compilation.GetTypeByMetadataName(name) : null;
            var type = compilation.GetSpecialType(special);
            if (!metadataFirst)
                byName = compilation.GetTypeByMetadataName(name);

            if (selected)
            {
                Assert.Equal(special, type.SpecialType);
                Assert.Same(compilation.Assembly, type.ContainingAssembly);
                Assert.Same(type, byName);
            }
            else
            {
                Assert.Equal(TypeKind.Error, type.TypeKind);
                Assert.Null(byName);
            }
        }
    }

    [Fact]
    public void NativeMetadataSelectionIsExplicitAndImmutable()
    {
        var original = new MetadataImportOptions("NativeCore");
        var native = original.WithNativeMetadata();
        Assert.False(original.UseNativeMetadata);
        Assert.True(native.UseNativeMetadata);
        Assert.True(native.WithObjectAssemblyName("NativeCore").UseNativeMetadata);
        Assert.False(native.WithNativeMetadata(false).UseNativeMetadata);
        Assert.False(CompilationOptions.NeoCLR.MetadataImportOptions!.UseNativeMetadata);
    }

    [Fact]
    public void NativeMetadataRejectsDotNetTargetWithoutLoadingReferences()
    {
        var options = CompilationOptions.DotNet.WithMetadataImportOptions(new MetadataImportOptions("NativeCore").WithNativeMetadata());
        var compilation = Compilation.Create("WrongTarget", [], [], options);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAVT003" &&
            diagnostic.GetMessage().Contains("requires the NeoCLR target"));
    }

    [Fact]
    public void NativeMetadataRejectsPortableReferencesInsteadOfFallingBack()
    {
        var options = CompilationOptions.NeoCLR.WithRuntimeTypeOfContract(null)
            .WithMetadataImportOptions(new MetadataImportOptions("NeoCLR.CoreProbe").WithNativeMetadata());
        var compilation = Compilation.Create("WrongReference", [], TestMetadataReferences.Default, options);
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAVT004" &&
            diagnostic.GetMessage().Contains("semantic references exclusively"));
    }

    [Fact]
    public void PresetSelectsExplicitCliContractsAndPreservesThemThroughCopies()
    {
        var preset = CompilationOptions.NeoCLR;
        var options = preset.WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
            .WithOptimizationLevel(OptimizationLevel.Release).WithRunAnalyzers(false);
        Assert.Equal(TargetPlatform.NeoCLR, options.TargetPlatform);
        Assert.Equal(new RuntimeDisposalContract("NeoCLR.CoreProbe", "System.Disposable", UseExceptionHandling: false), options.RuntimeDisposalContract);
        Assert.Null(CompilationOptions.DotNet.RuntimeDisposalContract);
        Assert.Equal("NeoCLR.CoreProbe", options.MetadataImportOptions!.CoreAssemblyName);
        Assert.Equal("NeoCLR.CoreProbe", options.TargetCoreAssemblyName);
        Assert.Equal(new RuntimeUnitContract("NeoCLR.CoreProbe", "System.Void"), options.RuntimeUnitContract);
        Assert.Equal(new RuntimeIterationContract("NeoCLR.CoreProbe", "System.Collections.Iterable`1",
            "System.Collections.Iterator`1", ArrayShapeTypeName: "System.Array`1"), options.RuntimeIterationContract);
        Assert.Equal(new RuntimePropagationContract("NeoCLR.CoreProbe", "System.Propagatable`3"), options.RuntimePropagationContract);
        Assert.Equal(new RuntimeTypeOfContract("NeoCLR.CoreProbe", "System.Introspection.TypeInfo",
            "System.Runtime.RuntimeContext"), options.RuntimeTypeOfContract);
        Assert.Equal(FrameworkProjectionMode.None, options.FrameworkProjectionMode);
        Assert.True(options.UseGraphemeChar);
        Assert.False(options.UseUnicodeScalarChar);
        Assert.True(options.UseHeapAsyncStateMachines);
        Assert.True(options.PropagateAsyncCancellation);
        Assert.False(options.CaptureAsyncExceptions);
        Assert.False(options.AllowArrayCovariance);
        Assert.False(options.AllowNullableValueTypes);
        Assert.Equal(OutputKind.ConsoleApplication, preset.OutputKind);
        Assert.NotSame(preset, CompilationOptions.NeoCLR);

        var dotnet = CompilationOptions.DotNet;
        Assert.Equal(TargetPlatform.DotNet, dotnet.TargetPlatform);
        Assert.Null(dotnet.TargetCoreAssemblyName);
        Assert.Null(dotnet.RuntimeUnitContract);
        Assert.False(dotnet.UseGraphemeChar);
        Assert.True(dotnet.AllowArrayCovariance);
        Assert.True(dotnet.AllowNullableValueTypes);
    }

    [Fact]
    public void UnionInterfaceNamesFollowExplicitAndLegacyNeoClrContracts()
    {
        Assert.Equal("System.Runtime.CompilerServices.UnionValue",
            new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR).UnionInterfaceTypeName);
        Assert.Equal("System.Runtime.CompilerServices.UnionValue",
            new DotNetRuntimeContract(CompilationOptions.DotNet.WithTargetCoreAssemblyName("NeoCLR.CoreProbe")).UnionInterfaceTypeName);
        Assert.Equal("System.Runtime.CompilerServices.IUnion",
            new DotNetRuntimeContract(CompilationOptions.DotNet).UnionInterfaceTypeName);
    }

    [Fact]
    public void AsyncInterfaceNamesFollowTheSelectedTargetContract()
    {
        var special = SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine;
        Assert.Equal("System.Runtime.CompilerServices.AsyncStateMachine",
            new NeoClrCliRuntimeContract(CompilationOptions.NeoCLR).GetSpecialTypeMetadataName(special));
        Assert.Equal("System.Runtime.CompilerServices.IAsyncStateMachine",
            new DotNetRuntimeContract(CompilationOptions.DotNet).GetSpecialTypeMetadataName(special));
        var dotnet = Compilation.Create("DotNetControl", [], TestMetadataReferences.Default, CompilationOptions.DotNet);
        Assert.Equal("IAsyncStateMachine", dotnet.GetSpecialType(special).Name);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    [Trait("Layer", "semantic-api")]
    public void NeoClrImportRecognizesStateMachineInterfaceAndRequiresNativeEmission()
        => VerifyUnprefixedStateMachineInterface(TargetPlatform.NeoCLR);

    [Fact]
    [Trait("Target", "DotNet")]
    [Trait("Layer", "emit")]
    public void DotNetLegacyCoreImportPreservesStateMachineInterfaceInCliMetadata()
        => VerifyUnprefixedStateMachineInterface(TargetPlatform.DotNet);

    private static void VerifyUnprefixedStateMachineInterface(TargetPlatform target)
    {
        var corePath = TestMetadataReferences.Default.OfType<PortableExecutableReference>()
            .Single(reference => Path.GetFileName(reference.FilePath) == "System.Runtime.dll").FilePath!;
        using var core = AssemblyDefinition.ReadAssembly(corePath);
        core.Name.Name = "NeoCLR.CoreProbe";
        core.Name.PublicKey = [];
        core.MainModule.GetType("System.Runtime.CompilerServices.IAsyncStateMachine").Name = "AsyncStateMachine";
        using var image = new MemoryStream();
        core.Write(image);
        var source = SyntaxTree.ParseText("""
            public static class Consumer {
                public static func Pass(state: System.Runtime.CompilerServices.AsyncStateMachine) -> System.Runtime.CompilerServices.AsyncStateMachine => state
            }
            """);
        var compilation = Compilation.Create("NeoClrAsyncNames", [source],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(image.ToArray())],
            CompilationOptions.NeoCLR.WithOutputKind(OutputKind.DynamicallyLinkedLibrary).WithRuntimeTypeOfContract(null)
                .WithTargetPlatform(target));
        var machine = compilation.GetSpecialType(SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine);
        Assert.Equal(TypeKind.Interface, machine.TypeKind);
        Assert.Equal("AsyncStateMachine", machine.Name);
        Assert.Equal("NeoCLR.CoreProbe", machine.ContainingAssembly.Name);
        Assert.Equal(SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine, machine.SpecialType);
        using var emitted = new MemoryStream();
        var result = compilation.Emit(emitted);
        if (target == TargetPlatform.NeoCLR)
        {
            // Import semantics do not authorize emission through the CLI backend.
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
            Assert.False(result.Success);
            Assert.Contains(result.Diagnostics, d => d.Id == "RAVT003");
            Assert.Equal(0, emitted.Length);
            return;
        }
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));
        emitted.Position = 0;
        using var consumer = AssemblyDefinition.ReadAssembly(emitted);
        var pass = consumer.MainModule.GetType("Consumer").Methods.Single(m => m.Name == "Pass");
        Assert.Equal("System.Runtime.CompilerServices.AsyncStateMachine", pass.ReturnType.FullName);
        Assert.Equal("NeoCLR.CoreProbe", pass.ReturnType.Scope.Name);
    }

    public static IEnumerable<object[]> InvalidConfigurations()
    {
        yield return [CompilationOptions.DotNet.WithTargetPlatform(TargetPlatform.NeoCLR)];
        yield return [CompilationOptions.NeoCLR.WithMetadataImportOptions(null)];
        yield return [CompilationOptions.NeoCLR.WithMetadataImportOptions(new MetadataImportOptions("System.Runtime"))];
        yield return [CompilationOptions.NeoCLR.WithTargetCoreAssemblyName("System.Runtime")];
        yield return [CompilationOptions.NeoCLR.WithRuntimeUnitContract(null)];
        yield return [CompilationOptions.NeoCLR.WithRuntimeUnitContract(new("NeoCLR.CoreProbe", "System.ValueTuple"))];
    }

    [Theory]
    [MemberData(nameof(InvalidConfigurations))]
    public void InconsistentProfileRejectsBeforeLoadingOrWriting(CompilationOptions options)
    {
        var compilation = Compilation.Create("InvalidProfile", [SyntaxTree.ParseText("class Example {}")], [], options);
        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal("RAVT003", diagnostic.Id);
        Assert.Contains("neoCLR CLI profile", diagnostic.GetMessage());
        using var output = new MemoryStream();
        output.Write([1, 2, 3]);
        Assert.False(compilation.Emit(output).Success);
        Assert.Equal(new byte[] { 1, 2, 3 }, output.ToArray());
    }

    [Fact]
    public void ConsistentPresetStillRequiresSuppliedReferences()
    {
        var compilation = Compilation.Create("MissingReferences", [], [], CompilationOptions.NeoCLR);
        Assert.Equal("RAVT004", Assert.Single(compilation.GetDiagnostics()).Id);
        using var output = new MemoryStream();
        Assert.False(compilation.Emit(output).Success);
        Assert.Equal(0, output.Length);
    }
}
