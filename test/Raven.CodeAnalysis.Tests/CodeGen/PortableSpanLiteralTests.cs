using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class PortableSpanLiteralTests
{
    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("Span")]
    [InlineData("ReadOnlySpan")]
    public void NonemptyLiteralRequiresViewAndArraySupport(string view)
    {
        // Match the neoCLR array conversion contract without relying on host span operators.
        var contract = SyntaxTree.ParseText($$"""
            module System
            public ref struct {{view}}<T> {
                static func implicit(source: T[]) -> {{view}}<T> => default({{view}}<T>)
            }
            """);
        var tree = SyntaxTree.ParseText($$"""
            public static class Consumer {
                public static func Run() {
                    let bytes: System.{{view}}<byte> = [1b, 2b]
                }
            }
            """);
        var compilation = Compilation.Create("SpanLiteral", [tree, contract], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var method = (IMethodSymbol)model.GetDeclaredSymbol(syntax)!;

        bool CanLower(bool arrays, bool spans, out string? detail)
        {
            var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
                Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
                allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsArrays: arrays,
                allowsGenericClassOwners: true, allowsManagedReferences: true, allowsExternalValueSignatures: true,
                allowsRefLikeType: _ => true, allowsSpanLiteral: type => spans && type.Name == view);
            var success = LinearMethodBody.TryLower(method, model, syntax.Body!, _ => false,
                out _, out var failure, capabilities);
            detail = failure?.Detail;
            return success;
        }

        Assert.True(CanLower(true, true, out var detail), detail);
        Assert.False(CanLower(false, true, out _));
        Assert.False(CanLower(true, false, out _));
    }
}
