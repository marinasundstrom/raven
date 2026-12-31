using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class MethodPrefixFixture
{
    public int Value { get; set; }
    public event Action Changed { add { } remove { } }
    public int get_Value(int fallback) => fallback;
    public int set_Option() => 2;
    public int add_Item() => 3;
    public int remove_Item() => 4;
    public int op_Custom() => 5;
    public static int op_Implicit() => 6;
}

[Trait("Target", "DotNet")]
public sealed class ImportedMethodPrefixTests
{
    private static Compilation Create(SyntaxTree tree) =>
        Compilation.Create("MethodPrefixes", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(MethodPrefixFixture).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OrdinaryMethodsSurviveBothLookupOrders(bool namedFirst)
    {
        var type = Create(SyntaxTree.ParseText("")).GetTypeByMetadataName(typeof(MethodPrefixFixture).FullName!)!;
        string[] names = ["get_Value", "set_Option", "add_Item", "remove_Item", "op_Custom", "op_Implicit"];
        if (namedFirst)
        {
            foreach (var name in names)
                Assert.Single(type.GetMembers(name).OfType<MethodSymbol>().Where(m => m.AssociatedSymbol is null));
        }

        var members = type.GetMembers();
        foreach (var name in names)
        {
            var method = Assert.Single(members.OfType<MethodSymbol>().Where(m => m.Name == name && m.AssociatedSymbol is null));
            Assert.Equal(MethodKind.Ordinary, method.MethodKind);
            Assert.Contains(method, type.GetMembers(name));
        }
        var property = Assert.Single(members.OfType<PropertySymbol>(), p => p.Name == "Value");
        Assert.Equal(MethodKind.PropertyGet, property.GetMethod!.MethodKind);
        Assert.Equal(MethodKind.PropertySet, property.SetMethod!.MethodKind);
        Assert.Same(property, property.GetMethod.AssociatedSymbol);
        Assert.Single(members.OfType<EventSymbol>(), e => e.Name == "Changed");
    }

    [Fact]
    public void OrdinaryMethodHasNoConversionSuffixInDocumentation()
    {
        const string expected = "M:Raven.CodeAnalysis.Tests.Symbols.MethodPrefixFixture.op_Implicit";
        var type = Create(SyntaxTree.ParseText("")).GetTypeByMetadataName(typeof(MethodPrefixFixture).FullName!)!;
        var symbol = Assert.Single(type.GetMembers("op_Implicit").OfType<MethodSymbol>());
        Assert.Equal(expected, DocumentationCommentIdBuilder.GetMethodMemberId(symbol));
        Assert.Equal(expected, DocumentationCommentIdBuilder.GetMethodMemberId(typeof(MethodPrefixFixture).GetMethod("op_Implicit")!));
    }

    [Fact]
    public void CallsBindToOrdinaryMethodsAlongsidePropertyAccess()
    {
        var tree = SyntaxTree.ParseText("""
            import Raven.CodeAnalysis.Tests.Symbols.*
            class Consumer {
                func Read(x: MethodPrefixFixture) -> int {
                    return x.Value + x.get_Value(1) + x.set_Option() + x.add_Item() + x.remove_Item() + x.op_Custom() + MethodPrefixFixture.op_Implicit()
                }
            }
            """);
        var compilation = Create(tree);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var calls = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().ToArray();
        Assert.Equal(6, calls.Length);
        foreach (var call in calls)
            Assert.Equal(MethodKind.Ordinary, Assert.IsAssignableFrom<MethodSymbol>(model.GetSymbolInfo(call).Symbol).MethodKind);
    }

    [Fact]
    public void CompletionIncludesOrdinaryMethodsAndHidesAccessors()
    {
        const string code = """
            import Raven.CodeAnalysis.Tests.Symbols.*
            class Consumer {
                func Read(x: MethodPrefixFixture) {
                    x.
                }
            }
            """;
        var tree = SyntaxTree.ParseText(code);
        var names = Create(tree).GetCompletions(tree, code.LastIndexOf('.') + 1).Select(item => item.DisplayText).ToArray();
        foreach (var name in new[] { "Value", "get_Value", "set_Option", "add_Item", "remove_Item", "op_Custom" })
            Assert.Contains(name, names);
        foreach (var name in new[] { "set_Value", "add_Changed", "remove_Changed" })
            Assert.DoesNotContain(name, names);
    }
}
