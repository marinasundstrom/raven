using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class TargetBindingCapabilityTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNetMalformedPredefinedTypeReturnsAnErrorSymbol()
    {
        var compilation = Create("");
        var syntax = SyntaxFactory.PredefinedType(SyntaxFactory.Identifier("Invalid"));
        Assert.Same(compilation.ErrorTypeSymbol, compilation.ResolvePredefinedType(syntax));
        Assert.Same(compilation.ErrorTypeSymbol, TypeSyntaxLookup.ResolveTypeArgument(compilation, syntax));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetQualifiedTypeArgumentLookupIgnoresTrivia()
    {
        var compilation = Create("class Consumer { static func Read(value: System . String) {} }");
        var syntax = Assert.Single(compilation.SyntaxTrees.Single().GetRoot().DescendantNodes().OfType<QualifiedNameSyntax>());
        var type = TypeSyntaxLookup.ResolveTypeArgument(compilation, syntax);
        Assert.Equal(SpecialType.System_String, type.SpecialType);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetDefaultKeepsReturnTypeAsAnOrdinaryGenericName()
    {
        var compilation = Create("""
            class ReturnType<T> {}
            class Consumer { static func Read(value: ReturnType<int>) -> ReturnType<int> => value }
            """);
        Assert.Equal(TargetPlatform.DotNet, compilation.Options.TargetPlatform);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var method = Assert.Single(compilation.GetTypeByMetadataName("Consumer")!.GetMembers("Read").OfType<MethodSymbol>());
        var result = Assert.IsAssignableFrom<NamedTypeSymbol>(method.ReturnType);
        Assert.Equal("ReturnType", result.Name);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(result.TypeArguments).SpecialType);
        Assert.True(SymbolEqualityComparer.Default.Equals(result, method.Parameters[0].Type));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrProjectsStructuralFunctionReturnType()
    {
        var compilation = Create("""
            class Consumer { static func Read(value: ReturnType<() -> int>) -> int => value }
            """, TargetPlatform.NeoCLR);
        var tree = compilation.SyntaxTrees.Single();
        var model = compilation.GetSemanticModel(tree);
        Assert.Empty(model.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var syntax = tree.GetRoot().DescendantNodes().OfType<GenericNameSyntax>().Single();
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(syntax).Type!.SpecialType);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetDefaultCharBindingAgreesWithPredefinedTypeApi()
    {
        var compilation = Create("class Consumer { static func Read(value: char) -> char => value }");
        var tree = compilation.SyntaxTrees.Single();
        var syntax = tree.GetRoot().DescendantNodes().OfType<PredefinedTypeSyntax>().First();
        var type = compilation.GetSemanticModel(tree).GetTypeInfo(syntax).Type;
        Assert.Equal(SpecialType.System_Char, type!.SpecialType);
        Assert.Same(compilation.ResolvePredefinedType(syntax), type);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrRejectsCharKeywordInBindingAndPredefinedTypeApi()
    {
        var compilation = Create("class Consumer { static func Read(value: char) {} }", TargetPlatform.NeoCLR);
        var tree = compilation.SyntaxTrees.Single();
        var syntax = tree.GetRoot().DescendantNodes().OfType<PredefinedTypeSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var type = model.GetTypeInfo(syntax).Type;
        Assert.True(type is null || type.TypeKind == TypeKind.Error);
        Assert.Equal(TypeKind.Error, compilation.ResolvePredefinedType(syntax).TypeKind);
        Assert.Contains(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error && d.Location.SourceSpan == syntax.Span);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetBindsGenericAndCovariantOverridesWithCliCapabilities()
        => AssertOverrideBinding(TargetPlatform.DotNet);

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoClrSemanticBindingSharesGenericAndCovariantOverridesWithHostReferences()
        => AssertOverrideBinding(TargetPlatform.NeoCLR);

    private static void AssertOverrideBinding(TargetPlatform target)
    {
        var compilation = Create("""
            class Box<T> { val Value: T; init(value: T) { Value = value } }
            open class Base {
                virtual func Accept<T>(value: Box<T>) -> T => value.Value
                virtual func Copy() -> Base => self
                virtual val Current: Base? => null
            }
            class Derived : Base {
                override func Accept<TResult>(value: Box<TResult>) -> TResult => value.Value
                override func Copy() -> Derived => self
                override val Current: Derived => self
            }
            """, target);
        Assert.True(compilation.SupportsCovariantMethodReturns);
        // Exercise shared binding only: host references are not a native core configuration.
        var model = compilation.GetSemanticModel(compilation.SyntaxTrees.Single());
        Assert.Empty(model.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var derived = compilation.GetTypeByMetadataName("Derived")!;
        Assert.True(Assert.Single(derived.GetMembers("Accept").OfType<MethodSymbol>()).IsOverride);
        Assert.True(Assert.Single(derived.GetMembers("Copy").OfType<MethodSymbol>()).IsOverride);
        Assert.True(Assert.Single(derived.GetMembers("Current").OfType<PropertySymbol>()).GetMethod!.IsOverride);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrUnitPointerBindingUsesSelectedVoidInBothContexts()
        => AssertUnitPointer(TargetPlatform.NeoCLR, SpecialType.System_Void);

    [Fact, Trait("Target", "DotNet")]
    public void DotNetUnitPointerBindingPreservesUnitInBothContexts()
        => AssertUnitPointer(TargetPlatform.DotNet, SpecialType.System_Unit);

    private static void AssertUnitPointer(TargetPlatform target, SpecialType expected)
    {
        var tree = SyntaxTree.ParseText("class C { static func Inspect(value: *()) {} }");
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithTargetPlatform(target).WithAllowUnsafe(true);
        if (target == TargetPlatform.NeoCLR)
            options = options.WithRuntimeUnitContract(CompilationOptions.NeoCLR.RuntimeUnitContract);

        var compilation = Compilation.Create("PointerBinding", [tree], TestMetadataReferences.Default, options);
        var syntax = Assert.Single(tree.GetRoot().DescendantNodes().OfType<PointerTypeSyntax>());
        var parent = compilation.GetSemanticModel(tree).GetBinder(syntax);
        var binder = new PointerProbe(compilation.Assembly, parent);
        var declared = Assert.IsAssignableFrom<PointerTypeSymbol>(binder.BindTypeSyntax(syntax).ResolvedType);
        var expression = Assert.IsAssignableFrom<PointerTypeSymbol>(binder.BindAsExpression(syntax));
        Assert.Equal(expected, declared.PointedAtType.SpecialType);
        Assert.Same(declared.PointedAtType, expression.PointedAtType);
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrFixedPointerPreservesUnitStorageUnderVoidContract()
        => AssertFixedUnitStorage(TargetPlatform.NeoCLR);

    [Fact, Trait("Target", "DotNet")]
    public void DotNetFixedPointerPreservesUnitStorage()
        => AssertFixedUnitStorage(TargetPlatform.DotNet);

    private static void AssertFixedUnitStorage(TargetPlatform target)
    {
        var tree = SyntaxTree.ParseText("class C { static func Inspect(value: ()) { use p = fixed &value } }");
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithTargetPlatform(target).WithAllowUnsafe(true);
        if (target == TargetPlatform.NeoCLR)
            options = options.WithRuntimeUnitContract(CompilationOptions.NeoCLR.RuntimeUnitContract);

        var compilation = Compilation.Create("FixedPointer", [tree], TestMetadataReferences.Default, options);
        var syntax = Assert.Single(tree.GetRoot().DescendantNodes().OfType<PrefixOperatorExpressionSyntax>(),
            node => node.Kind == SyntaxKind.FixedExpression);
        var binder = new PointerProbe(compilation.Assembly, compilation.GetSemanticModel(tree).GetBinder(syntax));
        var unit = compilation.GetSpecialType(SpecialType.System_Unit);
        var address = new BoundAddressOfExpression(null, unit);
        var result = Assert.IsType<BoundConversionExpression>(
            AddressBinding.BindFixed(binder, new DiagnosticBag(), address, syntax));
        Assert.Same(unit, Assert.IsAssignableFrom<PointerTypeSymbol>(result.Type).PointedAtType);
        Assert.True(result.Conversion.Exists && result.Conversion.IsImplicit);
    }

    private sealed class PointerProbe(Symbol owner, Binder parent) : BlockBinder(owner, parent)
    {
        internal TypeSymbol BindAsExpression(TypeSyntax syntax)
            => Assert.IsType<BoundTypeExpression>(BindTypeSyntaxAsExpression(syntax)).TypeSymbol;
    }

    private static Compilation Create(string source, TargetPlatform? target = null)
    {
        // Semantic-only native fixtures use host reference symbols, not a native
        // runtime core. These tests do not qualify native emission or execution.
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        if (target is { } platform)
            options = options.WithTargetPlatform(platform);
        return Compilation.Create("BindingCapabilities", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default, options);
    }
}
