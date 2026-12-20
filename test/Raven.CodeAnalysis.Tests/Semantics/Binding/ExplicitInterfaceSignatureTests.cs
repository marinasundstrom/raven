using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class ExplicitInterfaceSignatureTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("func Run(value: int) -> int", "func I.Run(value: string) -> int => 1")]
    [InlineData("func Run(value: int) -> int", "func I.Run(value: int) -> string => \"hello\"")]
    [InlineData("func Run(ref value: int) -> int", "func I.Run(value: int) -> int => 1")]
    [InlineData("func Run() -> int", "func I.Run<T>() -> int => 1")]
    [InlineData("func Run(value: int) -> int", "func I.Run() -> int => 1")]
    [InlineData("val Value: int { get; }", "val I.Value: string => \"hello\"")]
    [InlineData("val self[i: int]: int { get; }", "val I.self[i: string]: int { get => 1 }")]
    [InlineData("val self[i: int]: int { get; }", "val I.self[i: string]: int => 1")]
    [InlineData("event Changed: System.Action", "event I.Changed: System.Action<int> { add {} remove {} }")]
    public void SingleIncompatibleMemberDoesNotImplementSlot(string contract, string implementation)
    {
        var tree = SyntaxTree.ParseText($$"""
            interface I { {{contract}} }
            class C : I { {{implementation}} }
            """);
        var compilation = Compilation.Create("SlotMismatch", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        Assert.Single(compilation.GetDiagnostics(), d => d.Descriptor == CompilerDiagnostics.ExplicitInterfaceMemberNotFound);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void GenericImplementationSelectsDeclaredSlotAcrossTrees(bool implementationFirst)
    {
        var contract = SyntaxTree.ParseText("""
            interface I {
                func Run<T>(value: T) -> T
                func Run(value: int) -> int
            }
            """);
        var implementation = SyntaxTree.ParseText("""
            class C : I {
                func I.Run<U>(value: U) -> U => value
                func I.Run(value: int) -> int => value
            }
            """);
        SyntaxTree[] trees = implementationFirst ? [implementation, contract] : [contract, implementation];
        var compilation = Compilation.Create("GenericSlots", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(implementation);
        foreach (var syntax in implementation.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>())
        {
            var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(syntax));
            var slot = Assert.Single(method.ExplicitInterfaceImplementations);
            Assert.Equal(syntax.TypeParameterList?.Parameters.Count ?? 0, slot.Arity);
            Assert.Same(contract, Assert.Single(slot.DeclaringSyntaxReferences).SyntaxTree);
            if (slot.Arity != 0)
                Assert.Same(Assert.Single(slot.TypeParameters), slot.ReturnType);
        }
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }
}
