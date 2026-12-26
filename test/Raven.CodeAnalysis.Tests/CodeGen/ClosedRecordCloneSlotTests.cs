using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "NeoCLR")]
public sealed class ClosedRecordCloneSlotTests
{
    [Theory]
    [InlineData(true, true, true)]
    [InlineData(true, false, false)]
    [InlineData(false, true, false)]
    public void NestedCloneOverrideRequiresVirtualSlotsAndClosedFamilies(bool slots, bool families, bool expected)
    {
        var tree = SyntaxTree.ParseText("""
            public sealed record class Reading() {
                record class Measured(Value: int) : Reading
            }
            """);
        var compilation = Compilation.Create("Reading", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var declaration = tree.GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Last();
        var owner = (NamedTypeSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration)!;
        var clone = owner.GetMembers(compilation.RuntimeRecordCloneMethodName).OfType<MethodSymbol>().Single();
        var capabilities = new EmissionCapabilities([], [], allowsClassVirtualSlots: slots, allowsClosedClassFamilies: families);

        Assert.True(clone.IsOverride);
        Assert.Equal(expected, SourceCallablePlan.IsClassVirtualSlot(clone, capabilities));
    }
}
