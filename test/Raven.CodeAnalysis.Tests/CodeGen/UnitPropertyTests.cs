using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class UnitPropertyTests
{
    private static Compilation Create() => Compilation.Create("UnitProperties",
        [SyntaxTree.ParseText("""
            public union Choice {
                case Done(value: unit)
                case Some(value: int)
                case None
            }

            public class Sample {
                public val Value: unit => ()
                public func Finish() -> unit { return () }
                static func Make() -> Choice => .Done
                static func Read(choice: Choice) -> int => choice match {
                    .Done => 42
                    _ => 0
                }
                public static func Run() -> int => Read(Make())
            }
            """)],
        TestMetadataReferences.Default,
        new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_UnitCasePatternConsumesAValue()
    {
        var compilation = Create();
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var sample = loaded.Assembly.GetType("Sample", throwOnError: true)!;
        Assert.Equal(42, sample.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_GetterSignatureMatchesPropertyAndOrdinaryMethodReturnsVoid()
    {
        var compilation = Create();
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var sample = loaded.Assembly.GetType("Sample", throwOnError: true)!;
        var property = sample.GetProperty("Value")!;
        Assert.Equal("System.Unit", property.PropertyType.FullName);
        Assert.Equal(property.PropertyType, property.GetMethod!.ReturnType);
        Assert.Equal(property.PropertyType, property.GetValue(Activator.CreateInstance(sample))!.GetType());
        Assert.Equal(typeof(void), sample.GetMethod("Finish")!.ReturnType);
        var payload = loaded.Assembly.GetType("Choice+Done", throwOnError: true)!.GetProperty("Value")!;
        Assert.Equal(payload.PropertyType, payload.GetMethod!.ReturnType);
    }

    [Fact, Trait("Target", "Shared")]
    public void Portable_UnitGetterNeedsStorageAndOrdinaryMethodDoesNot()
    {
        var compilation = Create();
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var sample = compilation.GetTypeByMetadataName("Sample")!;
        var getter = sample.GetMembers("Value").OfType<PropertySymbol>().Single().GetMethod!;
        var finish = sample.GetMembers("Finish").OfType<MethodSymbol>().Single();
        Assert.True(LinearMethodBody.ReturnsValue(getter));
        Assert.False(LinearMethodBody.ReturnsValue(finish));
        Assert.False(PrimitiveCallableSignature.TryCreate(getter, out _));
    }
}
