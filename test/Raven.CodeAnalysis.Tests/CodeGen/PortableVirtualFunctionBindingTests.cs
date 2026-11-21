using System.Reflection;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class PortableVirtualFunctionBindingTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    [Trait("Target", "Shared")]
    public void VirtualMethodReferenceRequiresDispatchCapabilityAndSelectsOverride(bool enabled)
    {
        var tree = SyntaxTree.ParseText("""
            public open class Parent { virtual func Read() -> int => 7 }
            public class Child : Parent { override func Read() -> int => 42 }
            public static class Factory {
                public static func Make(reader: Parent) -> () -> int { return reader.Read }
            }
            """);
        var compilation = Compilation.Create("VirtualFunctionBinding" + enabled, [tree],
            TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>()
            .Single(m => m.Identifier.ValueText == "Make");
        var model = compilation.GetSemanticModel(tree);
        var method = (IMethodSymbol)model.GetDeclaredSymbol(syntax)!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(),
            Enum.GetValues<LinearInstructionKind>(), Enum.GetValues<EmissionDeclarationKind>(),
            Enum.GetValues<Accessibility>(), allowsFunctionValues: true,
            allowsRootClassSignatures: true, allowsClassVirtualSlots: enabled,
            allowsLocalClassInheritance: true);
        var admitted = LinearMethodBody.TryLower(method, model, syntax.Body!, _ => false,
            out _, out var failure, capabilities);
        Assert.True(admitted == enabled, failure?.Detail);
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join("\n", emitted.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        var receiver = Activator.CreateInstance(assembly.GetType("Child")!)!;
        var callback = (Delegate)assembly.GetType("Factory")!.GetMethod("Make")!.Invoke(null, [receiver])!;
        Assert.Equal(42, callback.DynamicInvoke());
    }
}
