using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class FunctionKindConstraintTests
{
    private static Compilation Create(string source, TargetPlatform target = TargetPlatform.NeoCLR) =>
        Compilation.Create("FunctionConstraints", [SyntaxTree.ParseText(source)], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));

    private static IEnumerable<Diagnostic> Diagnostics(Compilation compilation) =>
        compilation.GetSemanticModel(compilation.SyntaxTrees.Single()).GetDiagnostics()
            .Concat(compilation.SyntaxTrees.Single().GetDiagnostics());

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NamedMethodInfersStructuralFunctionConstraint()
    {
        var compilation = Create("""
            class Registry {
                func Map<T: func>(handler: T) -> int => 1
            }
            class Consumer {
                func Handler(value: int) -> int => value
                func Register(registry: Registry) -> int => registry.Map(Handler)
            }
            """);
        Assert.DoesNotContain(Diagnostics(compilation), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(compilation.SyntaxTrees.Single());
        var call = compilation.SyntaxTrees.Single().GetRoot().DescendantNodes()
            .OfType<InvocationExpressionSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(call).Symbol);
        Assert.IsType<StructuralFunctionTypeSymbol>(Assert.Single(method.TypeArguments));
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(call).Type!.SpecialType);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void SyntaxExposesFunctionConstraintKeyword()
    {
        var tree = SyntaxTree.ParseText("class Slot<T> where T: func {}");
        var constraint = Assert.Single(tree.GetRoot().DescendantNodes().OfType<FunctionConstraintSyntax>());
        Assert.Equal(SyntaxKind.FuncKeyword, constraint.FuncKeyword.Kind);
    }

    [Theory]
    [InlineData("(int) -> int", true)]
    [InlineData("() -> ()", true)]
    [InlineData("int", false)]
    [InlineData("System.Func<int, int>", false)]
    [InlineData("System.Action", false)]
    [InlineData("Invokable", false)]
    [Trait("Target", "NeoCLR")]
    public void FunctionCategoryIsStructural(string argument, bool valid)
    {
        var compilation = Create($$"""
            class Signal<T> where T: func {}
            class Invokable { func Invoke() -> int => 42 }
            func Accept(value: Signal<{{argument}}>) -> int => 42
            """);
        var errors = Diagnostics(compilation).Where(d => d.Severity == DiagnosticSeverity.Error).ToArray();
        if (valid) Assert.Empty(errors);
        else Assert.Contains(errors, d => d.Id == "RAV0320");
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void SymbolicArgumentsMustCarryFunctionConstraint()
    {
        var valid = Create("class Signal<T> where T: func {}\nfunc Accept<F>(value: Signal<F>) where F: func {}");
        Assert.DoesNotContain(Diagnostics(valid), d => d.Severity == DiagnosticSeverity.Error);
        var invalid = Create("class Signal<T> where T: func {}\nfunc Accept<F>(value: Signal<F>) {}");
        Assert.Contains(Diagnostics(invalid), d => d.Id == "RAV0320");
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void OrdinaryTargetDoesNotEraseFunctionConstraint()
    {
        var compilation = Create("class Signal<T> where T: func {}", TargetPlatform.DotNet);
        Assert.Contains(Diagnostics(compilation), d => d.Id == "RAV0365");
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.False(emitted.Success);
        Assert.Equal(0, image.Length);
        Assert.Contains(emitted.Diagnostics, d => d.Id == "RAV0365");
    }

    [Theory]
    [InlineData("func")]
    [InlineData("class")]
    [InlineData("struct")]
    [InlineData("new()")]
    [InlineData("System.Object")]
    [Trait("Target", "NeoCLR")]
    public void FunctionCategoryCannotCombineWithOtherBounds(string bound)
    {
        var compilation = Create($"class Signal<T> where T: func, {bound} {{}}");
        Assert.Contains(Diagnostics(compilation), d => d.Id == "RAV0365");
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetMethodConstraintsCannotBeErased()
    {
        var compilation = Create("func Keep<F>(callback: F) -> F where F: func => callback", TargetPlatform.DotNet);
        Assert.Contains(Diagnostics(compilation), d => d.Id == "RAV0365");
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void GenericFunctionKindDoesNotInventAnInvocationSignature()
    {
        var compilation = Create("func Call<F>(callback: F) where F: func { callback(42) }");
        var diagnostics = Diagnostics(compilation).ToArray();
        Assert.DoesNotContain(diagnostics, d => d.Id == "RAV0365");
        Assert.Contains(diagnostics, d => d.Id is "RAV0030" or "RAV1955");
    }
    private static Compilation InspectionCompilation(string body, TargetPlatform target = TargetPlatform.NeoCLR)
    {
        var source = """
            namespace Contracts
            public interface Info {}
            public interface MethodInfo {}
            class Descriptor : Info, MethodInfo {}
            public class Context {
                static val Current: Context => Context()
                func GetTypeInfoFromHandle(handle: System.RuntimeTypeHandle) -> Info => Descriptor()
                func GetFunctionInfo(value: object) -> MethodInfo => Descriptor()
            }
            """ + "\n" + body;
        return Compilation.Create("Inspection", [SyntaxTree.ParseText(source)], TestMetadataReferences.DefaultWithRavenCore,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target)
                .WithRuntimeTypeOfContract(new("Inspection", "Contracts.Info", "Contracts.Context")));
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("T", "<T: func>", true)]
    [InlineData("() -> int", "", false)]
    public void NeoClrFunctionInspectionRequiresReceiverConversion(string type, string generic, bool needsBox)
    {
        var compilation = InspectionCompilation($$"""
            public static class Consumer {
                public static func Inspect{{generic}}(handler: {{type}}) -> MethodInfo => handler.Function
            }
            """);
        var tree = compilation.SyntaxTrees.Single();
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(Diagnostics(compilation), d => d.Severity == DiagnosticSeverity.Error);
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single(m => m.Identifier.ValueText == "Inspect");
        var method = (MethodSymbol)model.GetDeclaredSymbol(syntax)!;
        static EmissionCapabilities Capabilities(LinearInstructionKind? excluded = null) => new(
            Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>().Where(kind => kind != excluded),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
            allowsRootClassSignatures: true, allowsGenericMethods: true, allowsInterfaceSignatures: true,
            allowsExternalReferenceSignatures: true, allowsFunctionValues: true, allowsMethodFunctionTypeConstraints: true);
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, Capabilities()));
        var required = needsBox ? LinearInstructionKind.BoxToObject : LinearInstructionKind.ReferenceConvert;
        Assert.False(plan!.TryLowerBody(compilation, _ => false, out _, out var rejection, Capabilities(required)));
        Assert.Equal("unsupported structural function receiver conversion", rejection?.Detail);
        Assert.True(plan.TryLowerBody(compilation, _ => false, out _, out var failure, Capabilities()), failure?.Detail);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("T", "<T: func>")]
    [InlineData("() -> int", "")]
    public void NeoClrFunctionContractMembersAreDiscoverableAndBind(string type, string generic)
    {
        var compilation = InspectionCompilation($"func Inspect{generic}(handler: {type}) {{ let function = handler.Function }}");
        var tree = compilation.SyntaxTrees.Single();
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(Diagnostics(compilation), d => d.Severity == DiagnosticSeverity.Error);
        var access = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>().Single();
        var receiver = model.GetTypeInfo(access.Expression).Type!;
        var property = Assert.Single(receiver.GetMembers("Function").OfType<PropertySymbol>());
        Assert.Same(property, Assert.Single(receiver.GetMembers("Function").OfType<PropertySymbol>()));
        Assert.Equal("MethodInfo", property.Type.Name);
        Assert.NotNull(property.GetMethod);
        Assert.Null(property.SetMethod);
        Assert.Equal(property, model.GetSymbolInfo(access).Symbol);
        Assert.Equal(property.Type, model.GetTypeInfo(access).Type);
        if (type == "T") Assert.Empty(receiver.GetMembers("Invoke"));
        var completion = model.GetCompletions(access.Name.Span.Start).Select(item => item.DisplayText);
        Assert.Contains("Function", completion);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetDelegateDoesNotAcquireStructuralInspectionMember()
    {
        var compilation = InspectionCompilation("func Inspect(handler: () -> int) { let function = handler.Function }", TargetPlatform.DotNet);
        Assert.Contains(Diagnostics(compilation), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData("func Inspect<T>(handler: T) { let function = handler.Function }")]
    [InlineData("func Inspect<T: func>(handler: T) { handler.Function = handler.Function }")]
    public void NeoClrInspectionRequiresTheConstraintAndRemainsReadOnly(string body)
    {
        Assert.Contains(Diagnostics(InspectionCompilation(body)), d => d.Severity == DiagnosticSeverity.Error);
    }

}
