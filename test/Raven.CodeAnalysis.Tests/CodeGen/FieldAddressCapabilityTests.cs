using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class FieldAddressCapabilityTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("holder.Mutable", (int)LinearInstructionKind.FieldAddress)]
    [InlineData("holder.Frozen", (int)LinearInstructionKind.LocalAddress)]
    [InlineData("items[0]", (int)LinearInstructionKind.ElementAddress)]
    [InlineData("Holder<T>.Shared", null)]
    public void ConstrainedReceiverRequiresItsStorageCapability(string receiver, int? required)
    {
        var tree = SyntaxTree.ParseText($$"""
            public interface Counter {
                func Next() -> int
            }

            public class Holder<T> {
                public field Mutable: T
                public readonly field Frozen: T
                public static field Shared: T = default(T)

                public init(value: T) {
                    self.Mutable = value
                    self.Frozen = value
                }
            }

            public static class Consumer {
                static func Run<T>(holder: Holder<T>, items: T[]) -> int where T: Counter {
                    return {{receiver}}.Next()
                }
            }
            """);
        var app = Compilation.Create("ConstrainedStorage", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(app.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Last();
        var method = (MethodSymbol)app.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;

        static EmissionCapabilities Capabilities(LinearInstructionKind? excluded = null, bool references = true) => new(
            Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>().Where(kind => kind != excluded),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            Enum.GetValues<Accessibility>(), allowsRootClassSignatures: true, allowsRootClassLocals: true,
            allowsManagedReferences: references, allowsStaticFields: true, allowsGenericClassOwners: true, allowsGenericMethods: true,
            allowsGenericInstanceMethods: true, allowsConstructedFieldReferences: true, allowsArrays: true,
            allowsInterfaceSignatures: true, allowsInterfaceDispatch: true, allowsMethodInterfaceBounds: true);

        var capabilities = Capabilities();
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        Assert.False(plan!.TryLowerBody(app, _ => false, out _, out _, Capabilities(references: false)));
        if (required is null)
        {
            // Static loads are supported, but FieldAddress requires an instance.
            Assert.False(plan.TryLowerBody(app, _ => false, out _, out _, capabilities));
            return;
        }

        Assert.False(plan.TryLowerBody(app, _ => false, out _, out _, Capabilities((LinearInstructionKind)required.Value)));
        Assert.True(plan.TryLowerBody(app, _ => false, out _, out var failure, capabilities), failure?.Detail);
    }

    [Fact]
    public void NestedValueMutationRequiresFieldAddressCapability()
    {
        var app = Compilation.Create("FieldAddressAdmission", [SyntaxTree.ParseText("""
            struct Counter {
                public field Value: int
                public init(value: int) {
                    self.Value = value
                }
                func Increment() -> int {
                    Value = Value + 1
                    return Value
                }
            }
            class Holder<T> {
                public field Value: T
                public init(value: T) {
                    self.Value = value
                }
            }
            static class Consumer {
                static func Run() -> int {
                    let holder = Holder<Counter>(Counter(40))
                    let alias = holder
                    holder.Value.Increment()
                    alias.Value.Increment()
                    return holder.Value.Value
                }
            }
            """)], TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(app.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        EmissionCapabilities Capabilities(bool addresses) => new(Enum.GetValues<EmissionPrimitiveType>(),
            Enum.GetValues<LinearInstructionKind>().Where(kind => addresses || kind != LinearInstructionKind.FieldAddress),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassSignatures: true, allowsRootClassLocals: true, allowsManagedReferences: true,
            allowsGenericClassOwners: true, allowsGenericInstanceMethods: true, allowsConstructedFieldReferences: true);
        var syntax = app.SyntaxTrees[0].GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Last();
        var method = (MethodSymbol)app.GetSemanticModel(syntax.SyntaxTree).GetDeclaredSymbol(syntax)!;
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, Capabilities(true)));
        Assert.False(plan!.TryLowerBody(app, _ => false, out _, out _, Capabilities(false)));
        Assert.True(plan.TryLowerBody(app, _ => false, out _, out var failure, Capabilities(true)), failure?.Detail);
    }
}
