using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "NeoCLR")]
public sealed class RuntimeFailurePolicyContractTests
{
    [Fact]
    public void TerminalPolicyRequiresExplicitNativeSelectionAndMatchingOwner()
    {
        var method = CreateMethod();
        var contract = new RuntimeFailureContract("Runtime");
        Assert.True(contract.Matches(method));
        Assert.False(RuntimeFailureContract.IsTerminal(method, null));
        Assert.False(RuntimeFailureContract.IsTerminal(method, new CompilationOptions().WithRuntimeFailureContract(contract)));
        Assert.True(RuntimeFailureContract.IsTerminal(method, CompilationOptions.NeoCLR.WithRuntimeFailureContract(contract)));
        Assert.False(new RuntimeFailureContract("Other").Matches(method));
        Assert.False(new RuntimeFailureContract("Runtime", FunctionName: "Other").Matches(method));
        Assert.False(new RuntimeFailureContract("Runtime", NamespaceName: "Other").Matches(method));
        Assert.Equal(contract, new RuntimeFailureContract("Runtime"));
    }

    [Fact]
    public void InvalidFunctionShapesDoNotBecomeTerminalByName()
    {
        var contract = new RuntimeFailureContract("Runtime");
        var method = CreateMethod();
        MetadataSymbolFixture.Set(method, "get_IsStatic", false);
        Assert.False(contract.Matches(method));
        MetadataSymbolFixture.Set(method, "get_IsStatic", true);
        MetadataSymbolFixture.Set(method, "get_IsGenericMethod", true);
        Assert.False(contract.Matches(method));
        MetadataSymbolFixture.Set(method, "get_IsGenericMethod", false);
        MetadataSymbolFixture.Set(method, "get_DeclaredAccessibility", Accessibility.Private);
        Assert.False(contract.Matches(method));
        MetadataSymbolFixture.Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.False(contract.Matches(method));
        method = CreateMethod();
        MetadataSymbolFixture.Set(method, "get_ContainingType", MetadataSymbolFixture.Named("Runtime", "Ordinary"));
        Assert.False(contract.Matches(method));
    }

    private static MethodSymbol CreateMethod()
    {
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Panic");
        var assembly = MetadataSymbolFixture.Make<AssemblySymbol>(SymbolKind.Assembly, "Runtime");
        var ns = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "System");
        MetadataSymbolFixture.Set(ns, "get_IsGlobalNamespace", false);
        MetadataSymbolFixture.Set(ns, "ToMetadataName", "System");
        var text = MetadataSymbolFixture.Named("Runtime", "System.String");
        MetadataSymbolFixture.Set(text, "get_SpecialType", SpecialType.System_String);
        var parameter = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "message");
        MetadataSymbolFixture.Set(parameter, "get_RefKind", RefKind.None);
        MetadataSymbolFixture.Set(parameter, "get_Type", text);
        var unit = MetadataSymbolFixture.Named("Runtime", "System.Void");
        MetadataSymbolFixture.Set(unit, "get_SpecialType", SpecialType.System_Void);
        MetadataSymbolFixture.Set(method, "get_ContainingAssembly", assembly);
        MetadataSymbolFixture.Set(method, "get_ContainingNamespace", ns);
        MetadataSymbolFixture.Set(method, "get_IsStatic", true);
        MetadataSymbolFixture.Set(method, "get_IsGenericMethod", false);
        MetadataSymbolFixture.Set(method, "get_MethodKind", MethodKind.Ordinary);
        MetadataSymbolFixture.Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        MetadataSymbolFixture.Set(method, "get_ReturnType", unit);
        return method;
    }
}
