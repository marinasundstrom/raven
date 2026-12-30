using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class PortableAdmissionPlanContractTests
{
    [Fact]
    public void PrimitiveMappingPreservesResultDistinctionAndDepthLimit()
    {
        var integer = Type(SpecialType.System_Int32);
        Assert.True(CallableSignature.TryType(integer, false, out var value));
        Assert.Equal(EmissionPrimitiveType.Int32, value.Primitive);
        Assert.True(CallableSignature.TryType(integer, true, out value, depth: 15));
        Assert.False(CallableSignature.TryType(integer, true, out value, depth: 16));
        Assert.Equal(default, value);
        Assert.True(CallableSignature.TryType(Type(SpecialType.System_Void), true, out value));
        Assert.Equal(EmissionPrimitiveType.NoResult, value.Primitive);
    }

    [Fact]
    public void CallableRecordPreservesStorageEqualityAndCopy()
    {
        var parameters = ImmutableArray.Create(new EmissionType(Primitive: EmissionPrimitiveType.Int32));
        var signature = new CallableSignature(new(Primitive: EmissionPrimitiveType.NoResult), parameters);
        Assert.Equal(1, signature.ParameterCount);
        Assert.False(signature.ReturnsValue);
        Assert.Equal(signature, new CallableSignature(signature.ReturnType, parameters));
        Assert.NotEqual(signature, new CallableSignature(signature.ReturnType, ImmutableArray.Create(parameters[0])));
        var changed = signature with { IsInstance = true, ReturnType = new(Primitive: EmissionPrimitiveType.Int32) };
        Assert.True(changed.ReturnsValue);
        Assert.True(changed.IsInstance);
        Assert.False(signature.IsInstance);
        Assert.Equal(parameters, changed.ParameterTypes);
    }

    [Fact]
    public void InterfaceRelationshipRequiresExplicitExternalAdmission()
    {
        var owner = Make<AssemblySymbol>(SymbolKind.Assembly, "Owner");
        var external = Make<AssemblySymbol>(SymbolKind.Assembly, "External");
        var type = Type(SpecialType.None);
        Set(type, "get_TypeKind", TypeKind.Interface);
        Set(type, "get_ContainingAssembly", external);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Assert.False(SourceInterfacePlan.HasSupportedRelationship(type, owner, null));
        Assert.False(SourceInterfacePlan.HasSupportedRelationship(type, owner, new([], [])));
        var capabilities = new EmissionCapabilities([], [], allowsExternalInterfaceDeclarations: true);
        Assert.True(SourceInterfacePlan.HasSupportedRelationship(type, owner, capabilities));
        Set(type, "get_DeclaredAccessibility", Accessibility.Internal);
        Assert.False(SourceInterfacePlan.HasSupportedRelationship(type, owner, capabilities));
        Set(type, "get_ContainingAssembly", owner);
        var declaration = SyntaxTree.ParseText("interface I {}").GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single();
        Set(type, "get_DeclaringSyntaxReferences", ImmutableArray.Create(declaration.GetReference()));
        Assert.True(SourceInterfacePlan.HasSupportedRelationship(type, owner, null));
    }

    [Fact]
    public void ExternalBaseTraversalRejectsCyclesAndStopsAtObject()
    {
        var root = Type(SpecialType.System_Object);
        var first = Type(SpecialType.None);
        Set(first, "get_BaseType", root);
        Assert.True(SourceTypePlan.IsSupportedExternalBase(first));
        Assert.True(SourceTypePlan.IsFieldlessExternalBase(first));
        var second = Type(SpecialType.None);
        Set(second, "get_Name", "Second");
        Set(second, "get_MetadataName", "Second");
        Set(first, "get_BaseType", second);
        Set(second, "get_BaseType", first);
        Assert.False(SourceTypePlan.IsSupportedExternalBase(first));
        Assert.False(SourceTypePlan.IsFieldlessExternalBase(first));
        Set(first, "get_BaseType", null);
        Assert.False(SourceTypePlan.IsSupportedExternalBase(first));
        Assert.False(SourceTypePlan.IsFieldlessExternalBase(first));
    }

    [Fact]
    public void TypePlanKeepsSymbolIdentityAndQualifiedNames()
    {
        var type = Type(SpecialType.None);
        var plan = new SourceTypePlan(type, "Example", "Owner");
        Assert.Same(type, plan.Symbol);
        Assert.Equal("Example.Owner", plan.FullName);
        Assert.Equal("Owner", (plan with { Namespace = "" }).FullName);
        Assert.Equal(EmissionDeclarationKind.RootClass, plan.DeclarationKind);
        Set(type, "get_IsStatic", true);
        Assert.Equal(EmissionDeclarationKind.StaticType, plan.DeclarationKind);
        Set(type, "get_TypeKind", TypeKind.Enum);
        Assert.True(plan.IsValueType);
        Assert.Equal(EmissionDeclarationKind.Enum, plan.DeclarationKind);
    }

    [Fact]
    public void EnumPlanRequiresInt32StorageAndExplicitVisibilityAdmission()
    {
        var type = Type(SpecialType.None);
        Set(type, "get_TypeKind", TypeKind.Enum);
        Set(type, "get_EnumUnderlyingType", Type(SpecialType.System_Int32));
        Assert.False(SourceTypePlan.TryCreate(type, out var rejected));
        Assert.Null(rejected);
        var capabilities = new EmissionCapabilities([], [], [EmissionDeclarationKind.Enum], [Accessibility.Public]);
        Assert.True(SourceTypePlan.TryCreate(type, out var plan, capabilities));
        Assert.Same(type, plan!.Symbol);
        Assert.Equal(EmissionDeclarationKind.Enum, plan.DeclarationKind);
        Set(type, "get_DeclaredAccessibility", Accessibility.Internal);
        Assert.False(SourceTypePlan.TryCreate(type, out rejected, capabilities));
        Assert.Null(rejected);
        Set(type, "get_DeclaredAccessibility", Accessibility.Public);
        Set(type, "get_EnumUnderlyingType", Type(SpecialType.System_Int64));
        Assert.False(SourceTypePlan.TryCreate(type, out _, capabilities));
    }

    [Fact]
    public void InterfacePlanRetainsIdentityAndRequiresBothDeclarationCapabilities()
    {
        var type = Type(SpecialType.None);
        Set(type, "get_TypeKind", TypeKind.Interface);
        Set(type.ContainingNamespace!, "get_IsGlobalNamespace", false);
        var syntax = SyntaxTree.ParseText("interface Owner {}").GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single();
        Set(type, "get_DeclaringSyntaxReferences", ImmutableArray.Create(syntax.GetReference()));
        var capabilities = new EmissionCapabilities([], [], [EmissionDeclarationKind.Interface, EmissionDeclarationKind.InterfaceMethod], [Accessibility.Public], [Accessibility.Public]);
        Assert.True(SourceInterfacePlan.TryCreate(type, capabilities, out var plan));
        Assert.Same(type, plan!.Symbol);
        Assert.Equal("Example", plan.Namespace);
        Assert.Equal("Owner", plan.Name);
        Assert.Empty(plan.Methods);
        Assert.Empty(plan.Properties);
        Assert.False(SourceInterfacePlan.TryCreate(type, new([], [], [EmissionDeclarationKind.Interface], [Accessibility.Public], [Accessibility.Public]), out var rejected));
        Assert.Null(rejected);
    }

    [Fact]
    public void CallablePlanPreservesParametersAndRequiresAsyncCapability()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Run");
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_IsExtensionMethod", false);
        Set(method, "get_IsAsync", false);
        Set(method, "get_IsStatic", true);
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(method, "get_ReturnType", Type(SpecialType.System_Int32));
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.True(CallableSignature.TryCreate(method, out var signature));
        Assert.True(signature!.ReturnsValue);
        Assert.Empty(signature.ParameterTypes);
        Assert.False(signature.IsInstance);
        Set(method, "get_IsAsync", true);
        Assert.False(CallableSignature.TryCreate(method, out var rejected));
        Assert.Null(rejected);
        Assert.True(CallableSignature.TryCreate(method, out _, new([], [], [EmissionDeclarationKind.AsyncMethod])));
    }

    [Fact]
    public void GenericInterfaceRequiresSeparateVarianceAndDeclarationAdmission()
    {
        var type = Type(SpecialType.None);
        Set(type, "get_TypeKind", TypeKind.Interface);
        Set(type, "get_Arity", 1);
        var syntax = SyntaxTree.ParseText("interface Owner<T> {}").GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single();
        Set(type, "get_DeclaringSyntaxReferences", ImmutableArray.Create(syntax.GetReference()));
        var parameter = Make<TypeParameterSymbol>(SymbolKind.Type, "T", TypeKind.TypeParameter);
        Set(parameter, "get_Variance", VarianceKind.None);
        Set(parameter, "get_ConstraintKind", TypeParameterConstraintKind.None);
        Set(parameter, "get_ConstraintTypes", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray.Create(parameter));
        Set(type.ContainingNamespace!, "get_IsGlobalNamespace", false);
        EmissionCapabilities Capabilities(bool generic, bool variance) => new([], [],
            [EmissionDeclarationKind.Interface, EmissionDeclarationKind.InterfaceMethod],
            [Accessibility.Public], [Accessibility.Public],
            allowsGenericInterfaceDeclarations: generic, allowsInterfaceVariance: variance);
        Assert.False(SourceInterfacePlan.TryCreate(type, Capabilities(false, false), out _));
        Assert.True(SourceInterfacePlan.TryCreate(type, Capabilities(true, false), out _));
        Set(parameter, "get_Variance", VarianceKind.Out);
        Assert.False(SourceInterfacePlan.TryCreate(type, Capabilities(true, false), out _));
        Assert.True(SourceInterfacePlan.TryCreate(type, Capabilities(true, true), out _));
        Set(parameter, "get_ConstraintTypes", ImmutableArray.Create<TypeSymbol>(Type(SpecialType.System_Object)));
        Assert.False(SourceInterfacePlan.TryCreate(type, Capabilities(true, true), out _));
    }

    [Fact]
    public void InterfaceMethodPreservesOutParameterAndRejectsMissingReferenceCapability()
    {
        var type = Type(SpecialType.None);
        Set(type, "get_TypeKind", TypeKind.Interface);
        Set(type.ContainingNamespace!, "get_IsGlobalNamespace", false);
        var syntax = SyntaxTree.ParseText("interface Owner { func Read(out value: int) -> int }").GetRoot().DescendantNodes().OfType<InterfaceDeclarationSyntax>().Single();
        Assert.DoesNotContain(syntax.SyntaxTree.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Set(type, "get_DeclaringSyntaxReferences", ImmutableArray.Create(syntax.GetReference()));
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_RefKind", RefKind.Out);
        Set(parameter, "get_MacroRole", default(MacroParameterRole));
        Set(parameter, "get_HasExplicitDefaultValue", false);
        Set(parameter, "get_IsVarParams", false);
        Set(parameter, "get_Type", Type(SpecialType.System_Int32));
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(method, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_IsAbstract", true);
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_ReturnType", Type(SpecialType.System_Int32));
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(method));
        EmissionCapabilities Capabilities(bool references) => new([EmissionPrimitiveType.Int32], [],
            [EmissionDeclarationKind.Interface, EmissionDeclarationKind.InterfaceMethod],
            [Accessibility.Public], [Accessibility.Public], allowsManagedReferences: references);
        Assert.False(SourceInterfacePlan.TryCreate(type, Capabilities(false), out _));
        Assert.True(SourceInterfacePlan.TryCreate(type, Capabilities(true), out var plan));
        var signature = Assert.Single(plan!.Methods).Signature;
        Assert.Same(method, plan.Methods[0].Symbol);
        Assert.True(signature.IsInstance);
        Assert.True(Assert.Single(signature.ParameterTypes).IsByReference);
        Assert.Equal(0, Assert.Single(signature.OutParameters));
    }

    [Fact]
    public void FunctionSignatureRequiresCoreTransportAndRejectsByReferenceParameters()
    {
        var function = Type(SpecialType.None);
        Set(function, "get_TypeKind", TypeKind.Delegate);
        Set(function, "get_Name", "Func");
        Set(function.ContainingNamespace!, "ToDisplayString", "System");
        Set(function.ContainingNamespace!, "get_Name", "System");
        Set(function.ContainingNamespace!, "get_MetadataName", "System");
        var core = Make<AssemblySymbol>(SymbolKind.Assembly, "Core");
        Set(function, "get_ContainingAssembly", core);
        var baseType = Type(SpecialType.None);
        Set(baseType, "get_ContainingAssembly", core);
        Set(function, "get_BaseType", baseType);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_RefKind", RefKind.None);
        Set(parameter, "get_Type", Type(SpecialType.System_Int32));
        var invoke = Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        Set(invoke, "get_Parameters", ImmutableArray.Create(parameter));
        Set(invoke, "get_ReturnType", Type(SpecialType.System_Int32));
        Set(function, "GetMembers", ImmutableArray.Create<Symbol>(invoke));
        var capabilities = new EmissionCapabilities([EmissionPrimitiveType.Int32], [], allowsFunctionValues: true);
        Assert.True(CallableSignature.TryFunction(function, out var signature, capabilities));
        Assert.Equal(EmissionPrimitiveType.Int32, signature.ReturnType.Primitive);
        Assert.Equal(EmissionPrimitiveType.Int32, Assert.Single(signature.ParameterTypes).Primitive);
        Assert.False(CallableSignature.TryFunction(function, out _, capabilities, depth: 16));
        Set(parameter, "get_RefKind", RefKind.Ref);
        Assert.False(CallableSignature.TryFunction(function, out _, capabilities));
        Set(parameter, "get_RefKind", RefKind.None);
        Set(function, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Other"));
        Assert.False(CallableSignature.TryFunction(function, out _, capabilities));
    }

    [Fact]
    public void FailedSignatureOutputsAreNullableWithSuccessfulFlowContract()
    {
        var context = new System.Reflection.NullabilityInfoContext();
        foreach (var name in new[] { "TryFunction", "TryCreate" })
        {
            var method = typeof(CallableSignature).GetMethod(name,
                System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic)!;
            var output = method.GetParameters().Single(p => p.IsOut);
            Assert.Equal(System.Reflection.NullabilityState.Nullable, context.Create(output).WriteState);
            var attribute = Assert.Single(output.GetCustomAttributes(typeof(System.Diagnostics.CodeAnalysis.NotNullWhenAttribute), false));
            Assert.True(((System.Diagnostics.CodeAnalysis.NotNullWhenAttribute)attribute).ReturnValue);
        }
    }

    private static NamedTypeSymbol Type(SpecialType special)
    {
        var type = Named("Core", "Example.Owner");
        Set(type.ContainingNamespace!, "ToMetadataName", "Example");
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsStatic", false);
        Set(type, "get_IsClosed", false);
        Set(type, "get_IsSealedHierarchy", false);
        Set(type, "get_Arity", 0);
        Set(type, "get_DeclaredAccessibility", Accessibility.Public);
        Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        return type;
    }
}
