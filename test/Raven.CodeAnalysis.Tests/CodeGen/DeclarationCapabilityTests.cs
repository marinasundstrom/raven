using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public class DeclarationCapabilityTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true, false)]
    [InlineData(true, true)]
    [InlineData(false, false)]
    [InlineData(false, true)]
    public void MissingBodyTreePreservesDeclarationLocationAndAdmissionOrder(bool admitted, bool detached)
    {
        var compilation = Create();
        var tree = compilation.SyntaxTrees[0];
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan));
        var declaration = plan! with { Body = detached ? SyntaxFactory.IdentifierName("detached") : null };
        var capabilities = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            admitted ? [EmissionDeclarationKind.StaticMethod] : [], methodVisibilities: [Accessibility.Public]);

        Assert.False(declaration.TryLowerBody(compilation, _ => false, out var body, out var failure, capabilities));
        Assert.Null(body);
        Assert.Same(declaration.Syntax, failure!.Syntax);
        Assert.Equal(admitted ? "source callable body unavailable" : "target does not support declaration StaticMethod or its signature",
            failure.Detail);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void BodyFromAnotherCompilationReportsUnavailable()
    {
        var compilation = Create();
        var tree = compilation.SyntaxTrees[0];
        var syntax = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, ReflectionEmitCapabilities.Shared));
        Assert.False(plan!.TryLowerBody(Create(), _ => false, out var body, out var failure, ReflectionEmitCapabilities.Shared));
        Assert.Null(body);
        Assert.Same(plan.Syntax, failure!.Syntax);
        Assert.Equal("source callable body unavailable", failure.Detail);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CallableCategoriesDistinguishLogicalOwnership(bool allowFunction)
    {
        var compilation = Create();
        var tree = compilation.SyntaxTrees[0]; var model = compilation.GetSemanticModel(tree);
        var function = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single())!;
        var method = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var admitted = allowFunction ? EmissionDeclarationKind.AssemblyFunction : EmissionDeclarationKind.StaticMethod;
        var capabilities = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(), [admitted], methodVisibilities: [Accessibility.Public], functionVisibilities: [Accessibility.Public, Accessibility.Internal]);
        Assert.Equal(allowFunction, SourceCallablePlan.TryCreate(function, out var functionPlan, capabilities));
        Assert.Equal(!allowFunction, SourceCallablePlan.TryCreate(method, out var methodPlan, capabilities));
        var accepted = allowFunction ? functionPlan : methodPlan;
        Assert.Equal(admitted, accepted!.DeclarationKind);
        Assert.Equal(allowFunction, accepted.TypeOwner is null);
        Assert.Null(allowFunction ? methodPlan : functionPlan);
        // A plan collected without target admission cannot bypass the body boundary.
        Assert.True(SourceCallablePlan.TryCreate(allowFunction ? method : function, out var unadmitted));
        Assert.False(unadmitted!.TryLowerBody(compilation, _ => false, out var body, out var failure, capabilities));
        Assert.Null(body);
        Assert.Contains("target does not support declaration", failure!.Detail);
        Assert.Same(unadmitted.Syntax.SyntaxTree, failure.Syntax.SyntaxTree);
    }

    [Theory]
    [InlineData("public", Accessibility.Public)]
    [InlineData("internal", Accessibility.Internal)]
    public void AssemblyFunctionAccessRequiresIndependentAdmission(string modifier, Accessibility visibility)
    {
        var compilation = Compilation.Create("FunctionAccess", [SyntaxTree.ParseText($"{modifier} func Value() -> int => 42")],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var tree = compilation.SyntaxTrees[0];
        var syntax = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var symbol = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        var denied = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            [EmissionDeclarationKind.AssemblyFunction], methodVisibilities: [visibility]);
        Assert.False(SourceCallablePlan.TryCreate(symbol, out _, denied));
        var allowed = new[] { visibility };
        var profile = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            [EmissionDeclarationKind.AssemblyFunction], functionVisibilities: allowed);
        allowed[0] = Accessibility.Private;
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, profile));
        Assert.Equal(visibility, plan!.Visibility);
        Assert.True(plan.TryLowerBody(compilation, _ => false, out _, out var failure, profile), failure?.Detail);
        Assert.False(plan.TryLowerBody(compilation, _ => false, out _, out _, denied));
    }

    [Theory]
    [InlineData("namespace Example.Math\npublic func Value() -> int => 42")]
    [InlineData("namespace Example { namespace Math { public func Value() -> int => 42 } }")]
    public void NamespaceFunctionsRequireExplicitTargetAdmission(string source)
    {
        var compilation = Compilation.Create("NamespaceFunctions", [SyntaxTree.ParseText(source)],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var tree = compilation.SyntaxTrees[0];
        var syntax = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var symbol = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(syntax)!;
        var denied = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            [EmissionDeclarationKind.AssemblyFunction], functionVisibilities: [Accessibility.Public]);
        Assert.False(SourceCallablePlan.TryCreate(symbol, out _, denied));
        Assert.True(SourceCallablePlan.TryCreate(symbol, out var plan, ReflectionEmitCapabilities.Shared));
        Assert.Equal("Example.Math", plan!.Namespace);
        Assert.Equal("Value", plan.MetadataName);
        Assert.Null(plan.TypeOwner);
        Assert.True(plan.TryLowerBody(compilation, _ => false, out _, out var failure, ReflectionEmitCapabilities.Shared), failure?.Detail);
        Assert.False(plan.TryLowerBody(compilation, _ => false, out _, out _, denied));
    }

    [Fact]
    public void TypeCategoryIsIndependentAndProfilesOwnTheirInput()
    {
        var compilation = Create();
        var tree = compilation.SyntaxTrees[0]; var model = compilation.GetSemanticModel(tree);
        var symbol = (NamedTypeSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single())!;
        var declarations = new[] { EmissionDeclarationKind.StaticType };
        var capabilities = new EmissionCapabilities([], [], declarations, [Accessibility.Public]);
        declarations[0] = EmissionDeclarationKind.StaticMethod;
        Assert.True(SourceTypePlan.TryCreate(symbol, out var plan, capabilities));
        Assert.Equal("Helpers", plan!.Name);
        Assert.False(capabilities.Allows(EmissionDeclarationKind.StaticMethod));
        Assert.False(SourceTypePlan.TryCreate(symbol, out var rejected, new([], [])));
        Assert.Null(rejected);
        Assert.True(SourceTypePlan.TryCreate(symbol, out _, ReflectionEmitCapabilities.Shared));
    }

    [Fact]
    public void InternalTypeVisibilityRequiresExplicitAdmission()
    {
        var compilation = Compilation.Create("InternalDeclarations", [SyntaxTree.ParseText("internal static class Hidden { }")], TestMetadataReferences.Default);
        var tree = compilation.SyntaxTrees[0];
        var symbol = (NamedTypeSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single())!;
        var visibilities = new[] { Accessibility.Internal };
        var profile = new EmissionCapabilities([], [], [EmissionDeclarationKind.StaticType], visibilities);
        visibilities[0] = Accessibility.Public;
        Assert.True(SourceTypePlan.TryCreate(symbol, out var plan, profile));
        Assert.Equal(Accessibility.Internal, plan!.Visibility);
        Assert.False(SourceTypePlan.TryCreate(symbol, out _, new([], [], [EmissionDeclarationKind.StaticType], [Accessibility.Public])));
        Assert.False(SourceTypePlan.TryCreate(symbol, out _, new([], [], [EmissionDeclarationKind.StaticType])));
        Assert.True(SourceTypePlan.TryCreate(symbol, out _, ReflectionEmitCapabilities.Shared));
    }

    [Theory]
    [InlineData("internal", Accessibility.Internal)]
    [InlineData("private", Accessibility.Private)]
    public void MethodVisibilityNeedsExplicitAdmission(string keyword, Accessibility visibility)
    {
        var compilation = Compilation.Create("VisibilityPlans", [SyntaxTree.ParseText($"public static class C {{ {keyword} static func Value() -> int {{ 42 }} }}")],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var tree = compilation.SyntaxTrees[0];
        var method = (MethodSymbol)compilation.GetSemanticModel(tree).GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var allowed = new[] { visibility };
        var profile = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            [EmissionDeclarationKind.StaticMethod], methodVisibilities: allowed);
        allowed[0] = Accessibility.Public;
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, profile));
        Assert.Equal(visibility, plan!.Visibility);
        var publicOnly = new EmissionCapabilities([EmissionPrimitiveType.Int32], Enum.GetValues<LinearInstructionKind>(),
            [EmissionDeclarationKind.StaticMethod], methodVisibilities: [Accessibility.Public]);
        Assert.False(SourceCallablePlan.TryCreate(method, out _, publicOnly));
        Assert.False(plan.TryLowerBody(compilation, _ => false, out _, out _, publicOnly));
        Assert.True(plan.TryLowerBody(compilation, _ => false, out _, out var failure, profile), failure?.Detail);
    }

    private static Compilation Create() => Compilation.Create("Declarations", [SyntaxTree.ParseText("""
        func Main() -> int { Helpers.Value() }
        public static class Helpers {
            public static func Value() -> int { 42 }
        }
        """)], TestMetadataReferences.Default, new CompilationOptions(OutputKind.ConsoleApplication));
}
