using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class EnumZeroConversionTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("0", false)]
    [InlineData("1 - 1", false)]
    [InlineData("Zero", false)]
    [InlineData("(long)0", false)]
    [InlineData("(nint)0", false)]
    [InlineData("(nuint)0", false)]
    [InlineData("(nint)1 - (nint)1", false)]
    [InlineData("1", true)]
    [InlineData("value", true)]
    [InlineData("0.0", true)]
    [InlineData("(char)0", true)]
    public void DotNet_IntegerConstantZeroConvertsToEnum(string expression, bool rejected)
        => Verify(TargetPlatform.DotNet, expression, rejected);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("0", false)]
    [InlineData("1 - 1", false)]
    [InlineData("Zero", false)]
    [InlineData("(long)0", false)]
    [InlineData("(nint)0", false)]
    [InlineData("(nuint)0", false)]
    [InlineData("(nint)1 - (nint)1", false)]
    [InlineData("1", true)]
    [InlineData("value", true)]
    [InlineData("0.0", true)]
    [InlineData("(char)0", true)]
    public void NeoClr_IntegerConstantZeroConvertsToEnum(string expression, bool rejected)
        => Verify(TargetPlatform.NeoCLR, expression, rejected);

    private static void Verify(TargetPlatform target, string expression, bool rejected)
    {
        var tree = SyntaxTree.ParseText($$"""
            enum Flags { None, One }
            class Probe {
                const Zero: int = 0
                static func Accept(flags: Flags) -> Flags => flags
                static func Test(value: int, flags: Flags) -> bool {
                    let direct: Flags = {{expression}}
                    let optional: Flags? = {{expression}}
                    let argument = Accept({{expression}})
                    return (flags & Flags.One) == {{expression}} && {{expression}} != flags
                }
            }
            """);
        var compilation = Compilation.Create("EnumZeroConversion", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        // Host references exercise shared binding under each target policy, not native execution.
        var errors = compilation.GetSemanticModel(tree).GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (rejected)
            Assert.NotEmpty(errors);
        else
            Assert.Empty(errors);
    }
}
