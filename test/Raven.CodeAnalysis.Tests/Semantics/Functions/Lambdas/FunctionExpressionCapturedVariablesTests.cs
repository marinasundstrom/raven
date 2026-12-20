using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class FunctionExpressionCapturedVariablesTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void NestedLocalFunctionCapturesLambdaParameter(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Runner {
                static func Run(seed: int) -> int {
                    let outer = (offset: int) -> int => {
                        func Read() -> int => offset
                        return Read() + seed
                    }
                    return outer(2)
                }
            }
            """);
        var compilation = Compilation.Create("NestedCaptures", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var lambda = tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var local = lambda.DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var offset = Assert.IsAssignableFrom<ParameterSymbol>(Assert.Single(model.GetCapturedVariables(local)));
        Assert.Equal("offset", offset.Name);
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(local));
        Assert.Equal("offset", Assert.Single(model.GetCapturedVariables(method)).Name);
        Assert.Equal("seed", Assert.Single(model.GetCapturedVariables(lambda)).Name);
        Assert.True(model.IsCapturedVariable(offset));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("static", "")]
    [InlineData("", "static")]
    public void LocalFunctionCannotCaptureSelfAcrossStaticBoundary(string outerModifier, string localModifier)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                field value: int = 42
                {{outerModifier}} func Run() -> int {
                    return Local()
                    {{localModifier}} func Local() -> int => self.value
                }
            }
            """);
        var compilation = Compilation.Create("StaticCapture", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV2801");
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void LambdaLocalShadowsParameterByPosition(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Runner {
                static func Run() -> int {
                    let f = (offset: string) -> int => {
                        let n = offset.Length
                        let offset = 42
                        return offset
                    }
                    return f("hello")
                }
            }
            """);
        var compilation = Compilation.Create("LambdaShadow", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var uses = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Where(x => x.Identifier.ValueText == "offset").ToArray();
        Assert.Equal(2, uses.Length);
        Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(uses[1]).Symbol);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(uses[1]).Type?.SpecialType);
        Assert.IsAssignableFrom<ParameterSymbol>(model.GetSymbolInfo(uses[0]).Symbol);
        Assert.Equal(SpecialType.System_String, model.GetTypeInfo(uses[0]).Type?.SpecialType);
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        Assert.Contains(diagnostics, d => d.Id == "RAV0168");
    }

    [Fact]
    public void Lambda_CapturingParameter_ReportsParameterAsCapture()
    {
        var code = """
class Calculator {
    func Apply(input: int) -> int {
        let lambda = (offset: int) -> int => input + input + offset
        return lambda(2)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .First(node => node.Kind == SyntaxKind.ParenthesizedFunctionExpression);

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        Assert.Single(boundLambda.Parameters, p => p.Name == "offset");
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var capture = Assert.IsAssignableFrom<ParameterSymbol>(Assert.Single(boundLambda.CapturedVariables));
        Assert.Equal("input", capture.Name);
    }

    [Fact]
    public void Lambda_CapturingLocal_ReportsLocalAsCapture()
    {
        var code = """
class Calculator {
    func Apply() -> int {
        let factor = 3
        let lambda = (value: int) -> int => factor * value
        return lambda(4)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .First(node => node.Kind == SyntaxKind.ParenthesizedFunctionExpression);

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));

        var capture = Assert.Single(boundLambda.CapturedVariables);
        Assert.Equal("factor", capture.Name);
    }

    [Fact]
    public void NamedFunctionExpression_CapturesOuterLocal_FromSyntax()
    {
        var code = """
class Calculator {
    func Run() -> int {
        let offset = 2
        let transform = func Step(value: int) -> int {
            value + offset
        }

        transform(4)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        var model = compilation.GetSemanticModel(tree);
        var lambdaSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();

        var captures = model.GetCapturedVariables(lambdaSyntax);
        Assert.Contains(captures, static symbol => symbol is LocalSymbol { Name: "offset" });
    }

    [Fact]
    public void NamedFunctionExpression_CapturesOuterLocal_FromMethodSymbol()
    {
        var code = """
class Calculator {
    func Run() -> int {
        let offset = 2
        let transform = func Step(value: int) -> int {
            if value < 1
                offset
            else
                Step(value - 1)
        }

        transform(4)
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        var model = compilation.GetSemanticModel(tree);
        var stepInvocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single(inv => inv.Expression is IdentifierNameSyntax identifier && identifier.Identifier.ValueText == "Step");
        var symbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(stepInvocation).Symbol);

        var captures = model.GetCapturedVariables(symbol);
        Assert.Contains(captures, static captured => captured is LocalSymbol { Name: "offset" });
    }

    [Fact]
    public void NestedLambda_ReturnedAsFunctionValue_CapturesMutableOuterLocal()
    {
        var code = """
class CounterFactory {
    func Make(start: int) -> (int) -> int {
        var current = start
        let increment = (delta: int) -> int => {
            current = current + delta
            current
        }

        return increment
    }
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var lambdaSyntax = root
            .DescendantNodes()
            .OfType<ParenthesizedFunctionExpressionSyntax>()
            .Single();
        var declarators = root
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .ToDictionary(static declarator => declarator.Identifier.ValueText);

        var currentLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators["current"]));
        var incrementLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators["increment"]));
        var returnReference = root
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "increment");

        var boundLambda = Assert.IsType<BoundFunctionExpression>(model.GetBoundNode(lambdaSyntax));
        var captures = model.GetCapturedVariables(lambdaSyntax);
        var referencedReturnLocal = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(returnReference).Symbol);

        Assert.True(currentLocal.IsMutable);
        Assert.Contains(captures, symbol => SymbolEqualityComparer.Default.Equals(currentLocal, symbol));
        Assert.Contains(boundLambda.CapturedVariables, symbol => SymbolEqualityComparer.Default.Equals(currentLocal, symbol));
        Assert.True(SymbolEqualityComparer.Default.Equals(incrementLocal, referencedReturnLocal));
        Assert.Equal("int -> int", incrementLocal.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
        Assert.Equal("int -> int", boundLambda.DelegateType.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }
}
