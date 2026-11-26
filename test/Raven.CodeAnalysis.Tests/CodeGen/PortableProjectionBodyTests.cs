using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class PortableProjectionBodyTests
{
    [Theory]
    [InlineData("", false, true)]
    [InlineData("", true, false)]
    [InlineData(": ReturnType<T>", false, false)]
    [InlineData(": ReturnType<T>", true, true)]
    [Trait("Target", "NeoCLR")]
    public void FunctionReturnProjectionCanBeStoredInLocal(string annotation, bool ownerParameter, bool nullableInput)
    {
        var owner = ownerParameter ? "public class Consumer<T> where T: func" : "public static class Consumer";
        var method = ownerParameter ? "Roundtrip" : "Roundtrip<T>";
        var constraint = ownerParameter ? "" : "where T: func";
        var input = nullableInput ? "object?" : "object";
        var tree = SyntaxTree.ParseText($$"""
            {{owner}} {
                public static func {{method}}(value: {{input}}) -> object? {{constraint}} {
                    let result{{annotation}} = (ReturnType<T>)value
                    return result
                }
            }
            """);
        var compilation = Compilation.Create("ProjectedLocal", [tree], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var symbol = (IMethodSymbol)model.GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassLocals: true, allowsRootClassSignatures: true, allowsGenericMethods: true,
            allowsGenericClassOwners: true, allowsGenericStaticOwners: true,
            allowsExternalReferenceSignatures: true, allowsSpecialTypeConstraints: true,
            allowsFunctionReturnProjection: true, allowsFunctionTypeConstraints: true, allowsMethodFunctionTypeConstraints: true);
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }
}
