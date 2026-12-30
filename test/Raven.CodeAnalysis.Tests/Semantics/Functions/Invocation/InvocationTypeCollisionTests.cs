using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class InvocationTypeCollisionTests : CompilationTestBase
{
    public static IEnumerable<object[]> QueryOrders()
    {
        foreach (var collision in new[] { false, true })
            foreach (var inherited in new[] { false, true })
                foreach (var diagnosticsFirst in new[] { false, true })
                    foreach (var firstQuery in new[] { "invocation", "name", "type" })
                        yield return new object[] { collision, inherited, diagnosticsFirst, firstQuery };
    }

    [Theory]
    [MemberData(nameof(QueryOrders))]
    public void LexicalOverloadsTakePrecedenceOverConstructorShorthand(
        bool collision, bool inherited, bool diagnosticsFirst, string firstQuery)
    {
        var methods = """
            static func Consume(value: int) -> int => 1
            static func Consume(value: string) -> int => 2
            """;
        var source = "import System.*\n" + (collision ? "class Consume {}\n" : "") +
            (inherited
                ? "open class Base {\n" + methods + "\n}\nclass Probe : Base {\n"
                : "class Probe {\n" + methods + "\n") +
            "static func Run() -> unit { Consume(42)\nConsume(\"x\") } }";
        var (compilation, tree) = CreateCompilation(source);
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));

        var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        Assert.Equal(2, calls.Length);
        var parameterTypes = new[] { SpecialType.System_Int32, SpecialType.System_String };
        for (var index = 0; index < calls.Length; index++)
        {
            var call = calls[index];
            Symbol? nameSymbol = null;
            if (firstQuery == "name")
                nameSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(call.Expression).Symbol);
            if (firstQuery == "type")
                Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(call).Type?.SpecialType);

            var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(call).Symbol);
            if (nameSymbol is not null)
                Assert.True(SymbolEqualityComparer.Default.Equals(method, nameSymbol));
            Assert.Equal("Consume", method.Name);
            Assert.Equal(inherited ? "Base" : "Probe", method.ContainingType?.Name);
            Assert.Equal(parameterTypes[index], Assert.Single(method.Parameters).Type.SpecialType);
            Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(call).Type?.SpecialType);
            Assert.True(SymbolEqualityComparer.Default.Equals(method, model.GetSymbolInfo(call).Symbol));
        }

        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }
}

[Trait("Target", "NeoCLR")]
public sealed class NeoClrInvocationTypeCollisionTests : CompilationTestBase
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClr_WithHostReferences_ColdQueryResolvesInheritedMethod(bool nameFirst)
    {
        const string source = """
            class Consume { }
            open class Base {
                static func Consume(value: int) -> int => value
            }
            class Probe : Base {
                static func Run() -> int => Consume(42)
            }
            """;
        var (compilation, tree) = CreateCompilation(source,
            options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var firstSymbol = model.GetSymbolInfo(nameFirst ? call.Expression : call).Symbol;
        var method = Assert.IsAssignableFrom<MethodSymbol>(firstSymbol);
        Assert.Equal("Consume", method.Name);
        Assert.Equal("Base", method.ContainingType?.Name);
        Assert.Equal(SpecialType.System_Int32, model.GetTypeInfo(call).Type?.SpecialType);
        Assert.True(SymbolEqualityComparer.Default.Equals(method, model.GetSymbolInfo(call).Symbol));
        // Host references validate shared binding, not native metadata or execution.
        Assert.DoesNotContain(model.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }
}
