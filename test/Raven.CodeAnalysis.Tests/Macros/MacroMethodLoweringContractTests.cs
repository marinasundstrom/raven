using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroMethodLoweringContractTests
{
    [Theory]
    [InlineData("MacroExecutionResult", "return __macroResult")]
    [InlineData("FreestandingMacroExpansionResult", "MacroExecutionResult.Freestanding(__macroResult)")]
    [InlineData("MacroExpansionResult", "MacroExecutionResult.Attached(__macroResult)")]
    [InlineData("ExpressionSyntax", "FreestandingMacroExpansionResult.FromNode(__macroResult)")]
    public void ReturnSyntaxFallbackPreservesResultCategory(string returnType, string expected)
    {
        var output = Lower($"class ExampleMacro {{ func Expand() -> {returnType} => value }}");
        Assert.Contains(expected, output);
        Assert.Contains("val Name: string => \"Example\"", output);
        Assert.Single(Parse(output).Members.OfType<MethodDeclarationSyntax>(), method => method.Identifier.ValueText == "Expand");
    }

    [Fact]
    public void DefaultsAndRequiredArgumentsRetainInvocationOrder()
    {
        var output = Lower("class ExampleMacro { func Expand(first: int, second: string = \"x\") -> ExpressionSyntax { return value } }");
        Assert.Contains("MacroParameterSource.Value, 0, 0, true", output);
        Assert.Contains("MacroParameterSource.Value, 1, 1, false", output);
        Assert.Contains("GetArgument<int>(0, \"first\")", output);
        Assert.Contains("GetArgumentOrDefault<string>(1, \"second\", \"x\")", output);
        var helper = Parse(output).Members.OfType<MethodDeclarationSyntax>().Single(method => method.Identifier.ValueText == "__ExpandAuthored");
        Assert.NotNull(helper.Body);
        Assert.Equal(2, helper.ParameterList.Parameters.Count);
    }

    [Fact]
    public void AuthoredNamesCapabilitiesAndOtherMembersArePreserved()
    {
        var output = Lower("""
            namespace Example {
                [Marker]
                public class CustomMacro : IMacroDefinition, ICapability {
                    val Name: string => "chosen"
                    val Namespace: string => "custom"
                    func Expand() -> ExpressionSyntax => __macroResult
                    func __ExpandAuthored() -> int => 1
                    val __macroExecution: int => 2
                }
            }
            """);
        var result = Parse(output);
        Assert.Single(result.AttributeLists);
        Assert.Contains("IMacroExecutor, ICapability", output);
        Assert.DoesNotContain(": IMacroDefinition", output);
        Assert.Contains("Expand(__macroExecution1:", output);
        Assert.Contains("let __macroResult1 = __ExpandAuthored1()", output);
        Assert.Single(result.Members.OfType<PropertyDeclarationSyntax>(), member => member.Identifier.ValueText == "Name");
        Assert.Single(result.Members.OfType<PropertyDeclarationSyntax>(), member => member.Identifier.ValueText == "Namespace");
        Assert.Contains("\"chosen\"", output);
        Assert.Contains("\"custom\"", output);
    }

    [Fact]
    public void SemanticReturnTypeSelectsAttachedApplication()
    {
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Expand");
        var resultType = Named("Raven.CodeAnalysis.Macros", "MacroExpansionResult");
        MetadataSymbolFixture.Set(method, "get_ReturnType", resultType);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var output = Lower("class ExampleMacro { func Expand() -> Alias => value }", method);
        Assert.Contains("MacroApplicationKind.Attached", output);
        Assert.Contains("MacroExecutionResult.Attached(__macroResult)", output);
    }

    [Theory]
    [InlineData("FreestandingMacroContext", "Context", "GetContext<FreestandingMacroContext>()", false)]
    [InlineData("TokenTreeMacroContext", "Context", "GetContext<TokenTreeMacroContext>()", true)]
    [InlineData("IMacroTokenStream", "TokenBody", "CreateTokenStream()", true)]
    public void InjectedInputsDoNotConsumeInvocationOrdinals(string typeName, string sourceKind, string retrieval, bool hasTokenBody)
    {
        var inputType = Named("Raven.CodeAnalysis.Macros", typeName);
        var ordinaryType = Named("System", "Int32");
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Expand");
        var injected = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "injected");
        var value = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        MetadataSymbolFixture.Set(injected, "get_Type", inputType);
        MetadataSymbolFixture.Set(value, "get_Type", ordinaryType);
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray.Create(injected, value));
        MetadataSymbolFixture.Set(method, "get_ReturnType", Named("Raven.CodeAnalysis.Macros", "MacroExecutionResult"));
        var output = Lower($"class ExampleMacro {{ func Expand(injected: {typeName}, value: int) -> MacroExecutionResult => result }}", method);
        Assert.Contains($"MacroParameterSource.{sourceKind}, 0, -1, false", output);
        Assert.Contains("MacroParameterSource.Value, 1, 0, true", output);
        Assert.Contains(retrieval, output);
        Assert.Equal(hasTokenBody, output.Contains("val HasTokenBody: bool => true"));
    }

    [Fact]
    public void GenericParametersKeepMetadataWhileExecutorUsesObject()
    {
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Expand");
        var parameter = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        MetadataSymbolFixture.Set(parameter, "get_Type", MetadataSymbolFixture.Parameter("T", 0));
        MetadataSymbolFixture.Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        MetadataSymbolFixture.Set(method, "get_ReturnType", Named("Raven.CodeAnalysis.Macros", "MacroExecutionResult"));
        var output = Lower("class GenericMacro<T> { func Expand(value: T) -> MacroExecutionResult => result }", method);
        Assert.Contains("MacroExecutorTypeParameter(\"T\", 0)", output);
        Assert.Contains("typeof(object), \"T\"", output);
        Assert.Contains("GetArgument<object>(0, \"value\")", output);
        Assert.Contains("func __ExpandAuthored(value: object)", output);
        Assert.Null(Parse(output).TypeParameterList);
    }

    private static NamedTypeSymbol Named(string namespaceName, string name, NamedTypeSymbol? baseType = null)
    {
        var global = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        MetadataSymbolFixture.Set(global, "get_IsGlobalNamespace", true);
        NamespaceSymbol parent = global;
        foreach (var segment in namespaceName.Split('.', StringSplitOptions.RemoveEmptyEntries))
        {
            var next = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, segment);
            MetadataSymbolFixture.Set(next, "get_IsGlobalNamespace", false);
            MetadataSymbolFixture.Set(next, "get_ContainingNamespace", parent);
            parent = next;
        }
        var type = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        MetadataSymbolFixture.Set(type, "get_ContainingNamespace", parent);
        MetadataSymbolFixture.Set(type, "get_BaseType", baseType);
        MetadataSymbolFixture.Set(type, "get_IsUnionCase", false);
        MetadataSymbolFixture.Set(type, "get_IsUnion", false);
        MetadataSymbolFixture.Set(type, "get_IsSealedHierarchy", false);
        MetadataSymbolFixture.Set(type, "get_Arity", 0);
        MetadataSymbolFixture.Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        MetadataSymbolFixture.Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        MetadataSymbolFixture.Set(type, "get_IsValueType", false);
        MetadataSymbolFixture.Set(type, "get_IsReferenceType", true);
        MetadataSymbolFixture.Set(type, "ToFullyQualifiedMetadataName", namespaceName + "." + name);
        return type;
    }

    private static string Lower(string source, Symbol? symbol = null)
        => MacroMethodLowering.Lower(source, Parse(source), new Services(symbol));

    private static ClassDeclarationSyntax Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
    }

    private sealed class Services(Symbol? symbol) : MacroLoweringServices
    {
        public Symbol? GetDeclaredSymbol(SyntaxNode declaration) => symbol;
    }
}
