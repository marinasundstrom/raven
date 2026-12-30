#if ISOLATED_RAVEN
extern alias Component;
using SourceCallablePlan = Component::Raven.CodeAnalysis.CodeGen.Portable.SourceCallablePlan;
using EmissionCapabilities = Component::Raven.CodeAnalysis.CodeGen.Portable.EmissionCapabilities;
using EmissionPrimitiveType = Component::Raven.CodeAnalysis.CodeGen.Portable.EmissionPrimitiveType;
using EmissionDeclarationKind = Component::Raven.CodeAnalysis.CodeGen.Portable.EmissionDeclarationKind;
using SourceAssemblySymbol = Component::Raven.CodeAnalysis.Symbols.SourceAssemblySymbol;
using ContainerServicesContract = Component::Raven.CodeAnalysis.SourceContainerServices;
using CallableSignature = Component::Raven.CodeAnalysis.CodeGen.Portable.CallableSignature;
using EmissionOverrideKind = Component::Raven.CodeAnalysis.CodeGen.Portable.EmissionOverrideKind;
using EmissionType = Component::Raven.CodeAnalysis.CodeGen.Portable.EmissionType;
using StringBuilderContract = Component::Raven.CodeAnalysis.CodeGen.Portable.ICallableDefinitionBuilder<string>;
#else
using ContainerServicesContract = Raven.CodeAnalysis.SourceContainerServices;
using StringBuilderContract = Raven.CodeAnalysis.CodeGen.Portable.ICallableDefinitionBuilder<string>;
#endif
#if !ISOLATED_RAVEN
using Raven.CodeAnalysis.CodeGen.Portable;
#endif
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class CallablePlanContractTests
{
    [Fact]
    public void RecordCloneAdmissionUsesSourceServicesWithoutCompilation()
    {
        var services = Make<ContainerServicesContract>(SymbolKind.Assembly, "Services");
        Set(services, "get_RecordCloneMethodName", "CopyRecord");
        var assembly = new SourceAssemblySymbol(services, "Owner", []);
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        Set(scope, "get_ContainingSymbol", assembly);
        Set(scope, "get_ContainingAssembly", assembly);
        Set(scope, "get_IsGlobalNamespace", false);
        var syntax = SyntaxTree.ParseText("record Owner()").GetRoot().DescendantNodes().OfType<RecordDeclarationSyntax>().Single();
        var root = Named("Core", "System.Object");
        Set(root, "get_SpecialType", SpecialType.System_Object);
        var owner = new SourceNamedTypeSymbol("Owner", root, TypeKind.Class, scope, null,
            scope, [], [syntax.GetReference()], declaredAccessibility: Accessibility.Public);
        owner.RegisterRecordModifier(true);
        var integer = Named("Core", "System.Int32");
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        var clone = new SourceMethodSymbol("CopyRecord", integer, [], owner, owner, scope, [], [],
            declaredAccessibility: Accessibility.Public);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), [],
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>());
        Assert.True(SourceCallablePlan.TryCreate(clone, out var plan, capabilities, syntax));
        Assert.Same(clone, plan!.Symbol);
        Assert.Same(syntax, plan.Body);
        Set(services, "get_RecordCloneMethodName", "DifferentCopy");
        Assert.False(SourceCallablePlan.TryCreate(clone, out plan, capabilities, syntax));
        Assert.Null(plan);
    }
    [Fact]
    public void NamespaceAndDeclarationSnapshotsRetainSourceOrder()
    {
        var outer = Make<NamespaceSymbol>(SymbolKind.Namespace, "Outer");
        Set(outer, "get_IsGlobalNamespace", false);
        var inner = Make<NamespaceSymbol>(SymbolKind.Namespace, "Inner");
        Set(inner, "get_IsGlobalNamespace", false);
        Set(inner, "get_ContainingNamespace", outer);
        var plan = Plan(inner);
        Assert.Equal("Outer.Inner", plan.Namespace);
        Assert.True(plan.IsAssemblyFunction);
        Assert.Equal(EmissionDeclarationKind.NamespacedAssemblyFunction, plan.DeclarationKind);
        Set(inner, "get_Name", "Changed");
        Assert.Equal("Outer.Inner", plan.Namespace);
        Assert.Equal("Outer.Changed", Plan(inner).Namespace);
        Assert.Equal("", Plan(null).Namespace);
        Set(inner, "get_IsGlobalNamespace", true);
        Assert.Equal("", Plan(inner).Namespace);
    }

    [Fact]
    public void BuilderReceivesLogicalPlanAndOnlyOverridesPhysicalName()
    {
        var plan = Plan(null);
        var builder = new Builder();
        Assert.Equal("PhysicalName", plan.Define(builder, "PhysicalName"));
        Assert.Same(plan, builder.Plan);
        Assert.Equal("LogicalName", plan.MetadataName);
        Assert.Equal("LogicalName", plan.Define(builder));
        var copy = plan with { IsSynthesizedStatic = true };
        Assert.Equal(Accessibility.Internal, copy.Visibility);
        Assert.Equal(Accessibility.Public, plan.Visibility);
        Assert.Same(plan.Symbol, copy.Symbol);
        Assert.Equal(plan, plan with { });
    }

    [Fact]
    public void DeclarationRequiresItsOwnVisibilityCapability()
    {
        var plan = Plan(null);
        var methodsOnly = new EmissionCapabilities([EmissionPrimitiveType.NoResult], [],
            [EmissionDeclarationKind.AssemblyFunction], methodVisibilities: [Accessibility.Public]);
        Assert.False(plan.IsSupportedBy(methodsOnly));
        var functions = new EmissionCapabilities([EmissionPrimitiveType.NoResult], [],
            [EmissionDeclarationKind.AssemblyFunction], functionVisibilities: [Accessibility.Public]);
        Assert.True(plan.IsSupportedBy(functions));
        Assert.False((plan with { IsSynthesizedStatic = true }).IsSupportedBy(functions));
    }

    [Fact]
    public void AuthoredMethodsAndAssemblyFunctionsRetainTheirBodiesAndOwners()
    {
        foreach (var function in new[] { false, true })
        {
            var tree = SyntaxTree.ParseText(function
                ? "func Run() -> int { return 1 }"
                : "class Owner { static func Run() -> int { return 1 } }");
            Assert.DoesNotContain(tree.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
            SyntaxNode declaration = function
                ? tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().Single()
                : tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
            SyntaxNode body = function ? ((FunctionStatementSyntax)declaration).Body! : ((MethodDeclarationSyntax)declaration).Body!;
            var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
            Set(scope, "get_IsGlobalNamespace", false);
            Set(scope, "get_ContainingAssembly", null);
            var owner = new SourceNamedTypeSymbol("Owner", null, TypeKind.Class, scope, null, scope, [], [],
                declaredAccessibility: Accessibility.Public);
            var integer = Named("Core", "System.Int32");
            Set(integer, "get_SpecialType", SpecialType.System_Int32);
            Set(integer, "get_IsNullable", false);
            var method = new SourceMethodSymbol("Run", integer, [], function ? scope : owner,
                function ? null : owner, scope, [], [declaration.GetReference()], declaredAccessibility: Accessibility.Public);
            var capabilities = new EmissionCapabilities([EmissionPrimitiveType.Int32], [],
                Enum.GetValues<EmissionDeclarationKind>(), methodVisibilities: [Accessibility.Public], functionVisibilities: [Accessibility.Public]);
            Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
            Assert.Same(body, plan!.Body);
            Assert.Same(declaration, plan.Syntax);
            Assert.Same(method, plan.Symbol);
            Assert.Equal(function, plan.IsAssemblyFunction);
            Assert.Same(function ? null : owner, plan.TypeOwner);
            Assert.Equal(function ? EmissionDeclarationKind.NamespacedAssemblyFunction : EmissionDeclarationKind.StaticMethod, plan.DeclarationKind);
            Assert.False(SourceCallablePlan.TryCreate(method, out var rejected, new([], [])));
            Assert.Null(rejected);
        }
    }

    [Fact]
    public void PropertyAndAccessorBodiesAreRetainedButBodylessAccessorsAreRejected()
    {
        foreach (var form in new[] { "=> 1", "{ get { return 1 } }", "{ get; }" })
        {
            var tree = SyntaxTree.ParseText("class Owner { static val Value: int " + form + " }");
            Assert.DoesNotContain(tree.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
            var property = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
            SyntaxNode declaration = property.ExpressionBody is not null ? property : property.AccessorList!.Accessors.Single();
            SyntaxNode? body = property.ExpressionBody ?? (SyntaxNode?)((AccessorDeclarationSyntax)declaration).Body;
            var method = MethodFor(declaration, MethodKind.PropertyGet);
            var admitted = SourceCallablePlan.TryCreate(method, out var plan, AllCapabilities());
            Assert.Equal(form != "{ get; }", admitted);
            if (admitted)
            {
                Assert.Same(body, plan!.Body);
                Assert.Same(declaration, plan.Syntax);
                Assert.Equal(EmissionDeclarationKind.PropertyAccessor, plan.DeclarationKind);
            }
            else Assert.Null(plan);
        }
    }

    [Fact]
    public void ExternMissingAndAmbiguousDeclarationsHaveNoPlan()
    {
        var tree = SyntaxTree.ParseText("class Owner { static func Run() -> int => 1 }");
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var external = MethodFor(declaration, MethodKind.Ordinary, isExtern: true);
        Assert.False(SourceCallablePlan.TryCreate(external, out var plan, AllCapabilities()));
        Assert.Null(plan);
        foreach (var references in new[] { Array.Empty<SyntaxReference>(), new[] { declaration.GetReference(), declaration.GetReference() } })
        {
            var method = MethodFor(declaration, MethodKind.Ordinary, references: references);
            Assert.False(SourceCallablePlan.TryCreate(method, out plan, AllCapabilities()));
            Assert.Null(plan);
        }
        var unsupported = MethodFor(tree.GetRoot(), MethodKind.Ordinary);
        Assert.False(SourceCallablePlan.TryCreate(unsupported, out plan, AllCapabilities()));
        Assert.Null(plan);
    }

    [Fact]
    public void ObjectOverridesRequireMatchingConcreteRootSlots()
    {
        foreach (var name in new[] { "ToString", "GetHashCode" })
        {
            var owner = Named("Core", "Example.Owner");
            var root = Named("Core", "System.Object");
            Set(root, "get_SpecialType", SpecialType.System_Object);
            var result = Named("Core", name == "ToString" ? "System.String" : "System.Int32");
            Set(result, "get_SpecialType", name == "ToString" ? SpecialType.System_String : SpecialType.System_Int32);
            Set(result, "get_IsNullable", false);
            var slot = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(slot, "get_IsStatic", false);
            Set(slot, "get_IsVirtual", true);
            Set(slot, "get_IsAbstract", false);
            Set(slot, "get_TypeParameters", System.Collections.Immutable.ImmutableArray<TypeParameterSymbol>.Empty);
            Set(slot, "get_Parameters", System.Collections.Immutable.ImmutableArray<ParameterSymbol>.Empty);
            Set(slot, "get_ContainingType", root);
            Set(slot, "get_ReturnType", result);
            SourceMethodSymbol Override(MethodSymbol target)
            {
                var method = new SourceMethodSymbol(name, result, [], owner, owner, owner.ContainingNamespace, [], [],
                    isStatic: false, isOverride: true, declaredAccessibility: Accessibility.Public);
                method.SetOverriddenMethod(target);
                return method;
            }
            var source = Override(slot);
            var expected = name == "ToString" ? EmissionOverrideKind.ObjectToString : EmissionOverrideKind.ObjectHashCode;
            Assert.Equal(expected, SourceCallablePlan.ClassifyOverride(source));
            Set(slot, "get_IsAbstract", true);
            Assert.Equal(EmissionOverrideKind.None, SourceCallablePlan.ClassifyOverride(source));
            Set(slot, "get_IsAbstract", false);
            MethodSymbol inherited = slot;
            for (var depth = 0; depth < 16; depth++) inherited = Override(inherited);
            Assert.Equal(expected, SourceCallablePlan.ClassifyOverride(Override(inherited)));
            Assert.Equal(EmissionOverrideKind.None, SourceCallablePlan.ClassifyOverride(Override(Override(inherited))));
            Set(slot, "get_Name", "Different");
            Assert.Equal(EmissionOverrideKind.None, SourceCallablePlan.ClassifyOverride(source));
        }
    }

    [Fact]
    public void ConstructorsRequireProvenInitializationBeforeAdmission()
    {
        foreach (var explicitBase in new[] { false, true })
        {
            var tree = SyntaxTree.ParseText("class Owner { init() " + (explicitBase ? ": base() " : "") + "{} }");
            Assert.DoesNotContain(tree.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
            var syntax = tree.GetRoot().DescendantNodes().OfType<ConstructorDeclarationSyntax>().Single();
            var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
            Set(scope, "get_IsGlobalNamespace", false);
            Set(scope, "get_ContainingAssembly", null);
            Set(scope, "ToMetadataName", "Example");
            var root = Named("Core", "System.Object");
            Set(root, "get_SpecialType", SpecialType.System_Object);
            var owner = new SourceNamedTypeSymbol("Owner", root, TypeKind.Class, scope, null, scope, [], [], declaredAccessibility: Accessibility.Public);
            var result = Named("Core", "System.Void");
            Set(result, "get_SpecialType", SpecialType.System_Void);
            Set(result, "get_IsNullable", false);
            var constructor = new SourceMethodSymbol(".ctor", result, [], owner, owner, scope, [], [syntax.GetReference()],
                isStatic: false, methodKind: MethodKind.Constructor, declaredAccessibility: Accessibility.Public);
            var capabilities = new EmissionCapabilities([EmissionPrimitiveType.NoResult], [],
                Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>());
            var admitted = SourceCallablePlan.TryCreate(constructor, out var plan, capabilities);
            // Explicit base syntax alone is insufficient: binding must supply its target.
            Assert.Equal(!explicitBase, admitted);
            if (admitted)
            {
                Assert.Same(syntax.Body, plan!.Body);
                Assert.Equal(EmissionDeclarationKind.Constructor, plan.DeclarationKind);
                Assert.Same(owner, plan.TypeOwner);
            }
            else Assert.Null(plan);
        }
    }

    private static EmissionCapabilities AllCapabilities() => new([EmissionPrimitiveType.Int32], [],
        Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>());

    private static SourceMethodSymbol MethodFor(SyntaxNode syntax, MethodKind kind, bool isExtern = false, SyntaxReference[]? references = null)
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        Set(scope, "get_IsGlobalNamespace", false);
        Set(scope, "get_ContainingAssembly", null);
        var owner = new SourceNamedTypeSymbol("Owner", null, TypeKind.Class, scope, null, scope, [], [], declaredAccessibility: Accessibility.Public);
        var integer = Named("Core", "System.Int32");
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        return new SourceMethodSymbol("Run", integer, [], owner, owner, scope, [], references ?? [syntax.GetReference()],
            methodKind: kind, isExtern: isExtern, declaredAccessibility: Accessibility.Public);
    }

    private static SourceCallablePlan Plan(NamespaceSymbol? scope)
    {
        var symbol = Make<MethodSymbol>(SymbolKind.Method, "LogicalName");
        Set(symbol, "get_ContainingNamespace", scope);
        Set(symbol, "get_DeclaredAccessibility", Accessibility.Public);
        var syntax = SyntaxTree.ParseText("").GetRoot();
        return new SourceCallablePlan(symbol, syntax, null, null, "LogicalName",
            new CallableSignature(new EmissionType(Primitive: EmissionPrimitiveType.NoResult), []));
    }

    private sealed class Builder : StringBuilderContract
    {
        public SourceCallablePlan? Plan { get; private set; }
        public string DefineMethod(string metadataName, SourceCallablePlan plan)
        {
            Plan = plan;
            return metadataName;
        }
    }

}
