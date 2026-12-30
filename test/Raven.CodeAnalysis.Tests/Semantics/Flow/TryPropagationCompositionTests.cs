using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class TryPropagationCompositionTests
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("", false)]
    [InlineData("", true)]
    [InlineData("class Result<T, E> {}", false)]
    [InlineData("class Result<T, E> {}", true)]
    [InlineData("namespace System\nclass Result<T, E> {}", false)]
    [InlineData("namespace System\nclass Result<T, E> {}", true)]
    public void DotNet_TryExpressionRequiresRuntimeResult(string declaration, bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText(declaration + "\nclass C { static func Run() { let value = try 1\n } }");
        var compilation = Compilation.Create("missing-result", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<TryExpressionSyntax>().Single();
        if (model.TryGetTypeInfo(syntax, out var available))
            Assert.Equal(TypeKind.Error, available.Type?.TypeKind);
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV1926", error.Id);
        Assert.Equal(syntax.TryKeyword.Span, error.Location.SourceSpan);
        Assert.Equal(TypeKind.Error, model.GetTypeInfo(syntax).Type?.TypeKind);
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_TryExpressionUsesRuntimeResultDespiteLocalNames(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Result<T, E> {}
            class C { static func Run(x: int) { let value = try x
            } }
            """);
        var compilation = Compilation.Create("runtime-result", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(
                Path.Combine(AppContext.BaseDirectory, "Raven.Core.dll"))],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var syntax = tree.GetRoot().DescendantNodes().OfType<TryExpressionSyntax>().Single();
        Assert.True(model.TryGetTypeInfo(syntax, out var available));
        var result = Assert.IsAssignableFrom<NamedTypeSymbol>(available.Type);
        Assert.True(SymbolEqualityComparer.Default.Equals(compilation.GetTypeByMetadataName("System.Result`2"), result.OriginalDefinition));
        Assert.Equal(SpecialType.System_Int32, result.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Exception, result.TypeArguments[1].SpecialType);
        Assert.True(SymbolEqualityComparer.Default.Equals(result, model.GetTypeInfo(syntax).Type));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AwaitPropagation_ExposesDistinctAwaitAndPropagationTypes(bool diagnosticsFirst)
    {
        const string source = """
import System.*
import System.Threading.Tasks.*
class C {
    static func Foo(gate: Task<Result<int, string>>) -> Task<Result<int, string>> => gate
    static async func Read(gate: Task<Result<int, string>>) -> Task<Result<int, string>> {
        let value = await Foo(gate)?
        return .Ok(value)
    }
}
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("await-propagation", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(
                Path.Combine(AppContext.BaseDirectory, "Raven.Core.dll"))],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var propagation = tree.GetRoot().DescendantNodes().OfType<PropagateExpressionSyntax>().Single();
        var awaitExpression = Assert.IsType<PrefixOperatorExpressionSyntax>(propagation.Expression);
        Assert.Equal(SyntaxKind.AwaitExpression, awaitExpression.Kind);
        Assert.Equal("Result", model.GetTypeInfo(awaitExpression).Type!.Name);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(propagation).Type!.SpecialType);
        Assert.IsAssignableFrom<AwaitOperation>(model.GetOperation(awaitExpression));
        Assert.IsAssignableFrom<PropagationOperation>(model.GetOperation(propagation));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void ExplicitPropagation_UnwrapsOneCarrierLayer(bool diagnosticsFirst, bool shorthand)
    {
        var source = """
import System.*

class C {
    static func Get() -> Result<int, Exception> => .Ok(42)

    static func Preserve() -> Result<Result<int, Exception>, Exception> {
        let inner = (try Get())?
        return .Ok(inner)
    }

    static func Flatten() -> Result<int, Exception> {
        let value = ((try Get())?)?
        return .Ok(value)
    }

    static func Describe() -> Result<string, Exception> {
        let description = (try 42)? match {
            42 => "answer"
            _ => "other"
        }
        return .Ok(description)
    }
}
""";
        if (shorthand)
            source = source.Replace("(try Get())?", "try Get()?")
                .Replace("(try 42)?", "try 42?");
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("try-composition", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(
                Path.Combine(AppContext.BaseDirectory, "Raven.Core.dll"))],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var declarations = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>()
            .ToDictionary(d => d.Identifier.ValueText);
        var inner = Assert.IsAssignableFrom<NamedTypeSymbol>(
            Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarations["inner"])).Type);
        Assert.Equal("Result", inner.Name);
        Assert.Equal(SpecialType.System_Int32, inner.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Int32,
            Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarations["value"])).Type.SpecialType);
        Assert.Equal(SpecialType.System_String,
            Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarations["description"])).Type.SpecialType);
        foreach (var syntax in tree.GetRoot().DescendantNodes().OfType<TryExpressionSyntax>())
            Assert.IsAssignableFrom<TryExpressionOperation>(model.GetOperation(syntax));
        foreach (var syntax in tree.GetRoot().DescendantNodes().OfType<PropagateExpressionSyntax>())
            Assert.IsAssignableFrom<PropagationOperation>(model.GetOperation(syntax));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }
}
