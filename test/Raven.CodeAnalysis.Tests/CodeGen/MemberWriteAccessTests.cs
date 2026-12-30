using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class MemberWriteAccessTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("stored = value")]
    [InlineData("self.stored = value")]
    public void DotNet_InitAccessorInitializesOwnReadonlyField(string assignment)
    {
        var compilation = Create($$"""
            public class Box {
                private readonly field stored: int
                val Value: int {
                    get => stored
                    init { {{assignment}} }
                }
            }
            public class Probe {
                static func Run() -> int {
                    let box = Box { Value = 42 }
                    return box.Value
                }
            }
            """);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var field = loaded.Assembly.GetType("Box")!.GetField("stored",
            System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic);
        Assert.True(field!.IsInitOnly);
        Assert.Equal(42, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData("Value = 42")]
    [InlineData("Box.Value = 42")]
    public void DotNet_StaticConstructorInitializesGetterOnlyAutoProperty(string assignment)
    {
        var compilation = Create($$"""
            public class Box {
                static val Value: int { get; }
                static init() { {{assignment}} }
            }
            """);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var property = loaded.Assembly.GetType("Box")!.GetProperty("Value")!;
        Assert.Null(property.SetMethod);
        Assert.Equal(42, property.GetValue(null));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("readonly field stored: int", "val Value: int { get => stored; init { let other = Box()\n other.stored = value } }", "RAV0191")]
    [InlineData("static readonly field stored: int", "val Value: int { get => stored; init { stored = value } }", "RAV0191")]
    [InlineData("readonly field stored: int", "var Value: int { get => stored; set { stored = value } }", "RAV0191")]
    [InlineData("static val Value: int { get; }", "init() { Value = 1 }", "RAV0200")]
    [InlineData("static val Value: int { get; }", "static func Change() { Value = 1 }", "RAV0200")]
    [InlineData("val Value: int { get; }", "val Other: int { get => Value; init { Value = value } }", "RAV0200")]
    public void InitializationPermissionsDoNotEscapeTheirStorage(string storage, string member, string expected)
    {
        var compilation = Create($$"""
            class Box {
                {{storage}}
                {{member}}
            }
            """);
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(expected, error.Id);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("stored")]
    [InlineData("base.stored")]
    public void DerivedInitAccessorCannotInitializeBaseReadonlyField(string target)
    {
        var compilation = Create($$"""
            open class Parent {
                readonly field stored: int
            }
            class Box : Parent {
                val Value: int { get => stored; init { {{target}} = value } }
            }
            """);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0191");
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("self.stored = value", false)]
    [InlineData("other.stored = value", true)]
    public void NeoClr_HostReferencesCheckReadonlyWritesDuringInitialization(string assignment, bool rejected)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Box(val other: Box) {
                readonly field stored: int
                static val DefaultValue: int { get; }
                static init() { DefaultValue = 1 }
                val Value: int { get => stored; init { {{assignment}} } }
            }
            """);
        var compilation = Compilation.Create("NeoClrMemberWrites", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var errors = compilation.GetSemanticModel(tree).GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (rejected)
            Assert.Equal("RAV0191", Assert.Single(errors).Id);
        else
            Assert.Empty(errors);
    }

    private static Compilation Create(string source) =>
        Compilation.Create("MemberWrites", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
}
