using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class PortableCollectionLiteralTests
{
    [Fact]
    [Trait("Target", "NeoCLR")]
    public void LowersLiteralWithParameterlessConstructorAndBoundAdd()
    {
        var tree = SyntaxTree.ParseText("""
            public class Numbers {
                public init() {}
                public func Add(value: int) {}
            }
            public static class Consumer {
                public static func Run() {
                    let numbers: Numbers = [11, 22]
                }
            }
            """);
        var compilation = Compilation.Create("ListLiteral", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Last();
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var method = (MethodSymbol)model.GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            Enum.GetValues<Accessibility>(), allowsRootClassLocals: true, allowsRootClassSignatures: true);
        Assert.True(LinearMethodBody.TryLower(method, model, syntax.Body!, _ => false,
            out _, out var failure, capabilities), failure?.Detail);
    }
}
