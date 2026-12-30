using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadPriorityContractTests
{
    [Theory]
    [InlineData("OverloadResolutionPriority(3)", 3)]
    [InlineData("System.Runtime.CompilerServices.OverloadResolutionPriorityAttribute(-4)", -4)]
    [InlineData("Other(7)", 0)]
    [InlineData("OverloadResolutionPriority(\"4\")", 0)]
    [InlineData("OverloadResolutionPriority(1, 2)", 0)]
    [InlineData("OverloadResolutionPriority", 0)]
    public void SourceDeclarationReadsOnlyRecognizedIntegerPriority(string attribute, int expected)
    {
        var syntax = SyntaxTree.ParseText($"class C {{ [{attribute}] static func Pick() -> int => 0 }}")
            .GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = Method();
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray.Create(syntax.GetReference()));
        Assert.Equal(expected, OverloadPriority.Get(method));
    }

    [Theory]
    [InlineData("static func +(left: C, right: C) -> C => left", false)]
    [InlineData("static func implicit(value: C) -> int => 0", true)]
    [InlineData("static func explicit(value: C) -> int => 0", true)]
    public void OperatorDeclarationsSupplySourcePriority(string declaration, bool conversion)
    {
        var tree = SyntaxTree.ParseText($"class C {{ [OverloadResolutionPriority(6)] {declaration} }}");
        Assert.Empty(tree.GetDiagnostics());
        SyntaxNode syntax = conversion
            ? tree.GetRoot().DescendantNodes().OfType<ConversionOperatorDeclarationSyntax>().Single()
            : tree.GetRoot().DescendantNodes().OfType<OperatorDeclarationSyntax>().Single();
        var method = Method();
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray.Create(syntax.GetReference()));
        Assert.Equal(6, OverloadPriority.Get(method));
    }

    [Theory]
    [InlineData("System.Runtime.CompilerServices", "OverloadResolutionPriorityAttribute", 4, 4)]
    [InlineData("CompilerServices", "OverloadResolutionPriorityAttribute", -2, -2)]
    [InlineData("Custom.CompilerServices", "OverloadResolutionPriorityAttribute", 5, 5)]
    [InlineData("Other", "OverloadResolutionPriorityAttribute", 4, 0)]
    [InlineData("System.Runtime.CompilerServices", "OtherAttribute", 4, 0)]
    [InlineData("System.Runtime.CompilerServices", "OverloadResolutionPriorityAttribute", "4", 0)]
    public void MetadataAttributeRequiresRecognizedIdentityAndIntegerValue(string nsName, string name, object value, int expected)
    {
        var method = Method();
        var attribute = Named("Library", name);
        NamespaceSymbol ns = new SourceNamespaceSymbol("", method, null, [], []);
        foreach (var part in nsName.Split('.'))
            ns = new SourceNamespaceSymbol(part, ns, ns, [], []);
        Set(attribute, "get_ContainingNamespace", ns);
        Set(method, "GetAttributes", ImmutableArray.Create(new AttributeData(attribute, method,
            [TypedConstant.CreatePrimitive(null, value)], [], null)));
        Assert.Equal(expected, OverloadPriority.Get(method));
    }

    [Theory]
    [InlineData(null, 0)]
    [InlineData(0, 0)]
    [InlineData(-2, -2)]
    [InlineData(7, 7)]
    public void ProviderPrioritySurvivesConstructedMethodIdentity(int? priority, int expected)
    {
        var definition = new ProviderMethod(priority);
        Assert.Equal(expected, OverloadPriority.Get(definition));
        Assert.Equal(expected, OverloadPriority.Get(new ConstructedMethodSymbol(definition, [])));
    }

    [Fact]
    public void OverrideUsesLeastDerivedDeclarationPriority()
    {
        var root = new ProviderMethod(2);
        var middle = new ProviderMethod(4);
        var leaf = new ProviderMethod(6);
        middle.SetOverriddenMethod(root);
        leaf.SetOverriddenMethod(middle);
        Assert.Equal(2, OverloadPriority.Get(leaf));
    }

    [Fact]
    public void SourceAttributeTakesPrecedenceOverProviderPriority()
    {
        var syntax = SyntaxTree.ParseText("class C { [OverloadResolutionPriority(-3)] static func Pick() -> int => 0 }")
            .GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        Assert.Equal(-3, OverloadPriority.Get(new ProviderMethod(9, syntax.GetReference())));
    }

    private static MethodSymbol Method()
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Pick");
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(method, "GetAttributes", ImmutableArray<AttributeData>.Empty);
        return method;
    }

    private sealed class ProviderMethod(int? priority, SyntaxReference? syntax = null)
        : SourceMethodSymbol("Pick", Named("Core", "Int32"), [], Named("Test", "Owner"), null, null,
            [], syntax is null ? [] : [syntax]), IMethodOverloadPriority
    {
        public bool TryGetOverloadResolutionPriority(out int value)
        {
            value = priority.GetValueOrDefault();
            return priority.HasValue;
        }
    }
}
