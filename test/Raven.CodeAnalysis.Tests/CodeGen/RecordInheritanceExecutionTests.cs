using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class RecordInheritanceExecutionTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNet_PositionalRecordInAnotherFileReusesInheritedStorage(bool derivedFirst)
    {
        var parent = SyntaxTree.ParseText("public open record Reading(Station: int)", path: "Reading.rvn");
        var child = SyntaxTree.ParseText("public record Measured(Station: int, Value: int) : Reading(Station)", path: "Measured.rvn");
        var compilation = Compilation.Create("SplitRecords", derivedFirst ? [child, parent] : [parent, child],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var measured = loaded.Assembly.GetType("Measured")!;
        var station = measured.GetProperty("Station")!;
        Assert.Equal(measured.BaseType, station.DeclaringType);
        var fields = measured.GetFields(System.Reflection.BindingFlags.DeclaredOnly |
            System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Instance);
        Assert.Single(fields);
        var sample = Activator.CreateInstance(measured, 3, 17);
        Assert.Equal(3, station.GetValue(sample));
        Assert.Equal(17, measured.GetProperty("Value")!.GetValue(sample));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DerivedFirstRecordReusesStorageThroughIntermediateFile()
    {
        var root = SyntaxTree.ParseText("public open record Reading(Station: int)", path: "Reading.rvn");
        var middle = SyntaxTree.ParseText("public open record Sample(Station: int, Time: int) : Reading(Station)", path: "Sample.rvn");
        var leaf = SyntaxTree.ParseText("""
            public record Measured(Station: int, Time: int, Value: int) : Sample(Station, Time)
            """, path: "Measured.rvn");
        var compilation = Compilation.Create("ThreeRecords", [leaf, middle, root],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("\n", result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var measured = loaded.Assembly.GetType("Measured")!;
        var sample = measured.BaseType!;
        var instance = Activator.CreateInstance(measured, 3, 5, 17);
        foreach (var (name, owner, value) in new[] { ("Station", sample.BaseType!, 3), ("Time", sample, 5), ("Value", measured, 17) })
        {
            var property = measured.GetProperty(name)!;
            Assert.Equal(owner, property.DeclaringType);
            Assert.Equal(value, property.GetValue(instance));
            Assert.Single(owner.GetFields(System.Reflection.BindingFlags.DeclaredOnly |
                System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Instance));
        }
    }

    [Fact, Trait("Target", "DotNet")]
    public void RecordSynthesis_DotNetCloneSkipsByRefConstructor()
    {
        var tree = SyntaxTree.ParseText("""
            open record Entity(Id: int) {
                init(ref other: Entity) : self(0) { }
            }
            record Item(Id: int, Name: string) : Entity(Id)
            public class Probe {
                static func Run() -> bool {
                    let original: Entity = Item(42, "first")
                    let copy = original with { }
                    return copy.Id == 42 && copy is Item && !System.Object.ReferenceEquals(original, copy)
                }
            }
            """);
        var compilation = Compilation.Create("RecordCopyOverload", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Theory]
    [InlineData("abstract override func ToString() -> string")]
    [InlineData("override func ToString() -> string => \"base\"")]
    public void ClosedRecordHierarchyPreservesAuthoredStringDispatch(string baseMember)
    {
        var tree = SyntaxTree.ParseText($$"""
            sealed record Platform permits Desktop, Mobile {
                {{baseMember}}
            }
            record Desktop(Build: int) : Platform {
                override func ToString() -> string => "Desktop ${Build}"
            }
            record Mobile : Platform {
                override func ToString() -> string => "Mobile"
            }
            public class Probe {
                static func Run() -> bool {
                    let desktop: Platform = Desktop(42)
                    let mobile: Platform = Mobile()
                    let boxed: System.Object = desktop
                    let boxedMobile: System.Object = mobile
                    return desktop.ToString() == "Desktop 42" && boxed.ToString() == "Desktop 42"
                        && mobile.ToString() == "Mobile" && boxedMobile.ToString() == "Mobile"
                        && "${desktop}" == "Desktop 42" && "${mobile}" == "Mobile"
                }
            }
            """);
        var compilation = Compilation.Create("ClosedRecordDisplay", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact]
    public void NestedClosedRecordCasesSupportPatternsAndObjectDisplay()
    {
        var tree = SyntaxTree.ParseText("""
            sealed record Platform() {
                override func ToString() -> string => "Platform"
                record Desktop(Build: int) : Platform {
                    override func ToString() -> string => "Desktop ${Build}"
                }
                record Mobile() : Platform {
                    override func ToString() -> string => "Mobile"
                }
            }
            public class Probe {
                private static func Classify(value: Platform) -> int => match value {
                    Platform.Desktop(let build) => build
                    Platform.Mobile => 0
                }
                static func Run() -> bool {
                    let value: Platform = Platform.Desktop(42)
                    let boxed: object = value
                    return Classify(value) == 42 && Classify(Platform.Mobile()) == 0
                        && boxed.ToString() == "Desktop 42" && "${value}" == "Desktop 42"
                }
            }
            """);
        var compilation = Compilation.Create("NestedClosedRecords", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_WithOnBaseTypedRecordCopiesDerivedStateBeforeUpdating()
    {
        var tree = SyntaxTree.ParseText("""
            open record Reading(Station: int)
            record Measured(Station: int, Value: int) : Reading(Station)
            public class Probe {
                static func Run() -> bool {
                    let original: Reading = Measured(3, 17)
                    let moved = original with { Station = 8 }
                    if moved is Measured copy && original is Measured source {
                        let adjusted = copy with { Value = 29 }
                        return !System.Object.ReferenceEquals(original, moved)
                            && !System.Object.ReferenceEquals(copy, adjusted)
                            && source.Station == 3 && source.Value == 17
                            && copy.Station == 8 && copy.Value == 17
                            && adjusted.Station == 8 && adjusted.Value == 29
                    }
                    return false
                }
            }
            """);
        var compilation = Compilation.Create("RecordClone", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact]
    public void BaseTypedEqualityObservesRuntimeTypeAndDerivedState()
    {
        var tree = SyntaxTree.ParseText("""
            open record Entity(Id: int)
            record Item(Id: int, Name: string) : Entity(Id)
            record Other(Id: int) : Entity(Id)
            record Leaf(Name: string) : Entity(7)
            public class Probe {
                public static func Run() -> bool {
                    let first: Entity = Item(1, "a")
                    let same: Entity = Item(1, "a")
                    let changed: Entity = Item(1, "b")
                    let unrelated: Entity = Other(1)
                    let original = Item(9, "copy")
                    let clone = original with { }
                    let root = Entity(1)
                    let contract: System.IEquatable<Entity> = first
                    return clone.Id == 9 && clone.Name == "copy" && first.Equals(same) && first == same && first != changed && !first.Equals(changed)
                        && first != unrelated && unrelated != first && first != root && root != first
                        && first.GetHashCode() == same.GetHashCode()
                        && contract.Equals(same) && !contract.Equals(changed)
                        && Leaf("x").ToString() == "Leaf { Id = 7, Name = x }"
                }
            }
            """);
        var compilation = Compilation.Create("RecordInheritance", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
