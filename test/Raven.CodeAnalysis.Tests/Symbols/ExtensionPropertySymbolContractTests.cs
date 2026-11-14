using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class ExtensionPropertySymbolContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndexersExposeOnlyIndexParameters(bool getter)
    {
        var receiver = Parameter("receiver", Type("Receiver"));
        var index = Parameter("index", Type("Index"));
        var value = Parameter("value", Type("Value"));
        var method = Accessor(getter ? "get_Item" : "set_Item", value.Type,
            getter ? [receiver, index] : [receiver, index, value]);
        var definition = new SynthesizedExtensionPropertySymbol(Type("Container"), [], [], getter ? method : null, getter ? null : method);
        Assert.True(definition.IsIndexer);
        Assert.Same(index, Assert.Single(definition.Parameters));
        Assert.Same(value.Type, definition.Type);
        var constructed = new ConstructedExtensionPropertySymbol(definition, getter ? method : null, getter ? null : method);
        Assert.Same(index, Assert.Single(constructed.Parameters));
        Assert.Same(definition, constructed.OriginalDefinition);
        Assert.Same(value.Type, constructed.Type);
    }

    [Theory]
    [InlineData("get_Length", "Length")]
    [InlineData("IFoo.set_Count", "Count")]
    [InlineData("Custom", "Custom")]
    public void AccessorNamesAndExplicitNamesArePreserved(string methodName, string expected)
    {
        var getter = Accessor(methodName, Type("Value"), []);
        var property = new SynthesizedExtensionPropertySymbol(Type("Container"), [], [], getMethod: getter);
        Assert.Equal(expected, property.Name);
        Assert.Empty(property.Parameters);
        Assert.False(property.IsIndexer);
        Assert.Equal(Accessibility.Public, property.DeclaredAccessibility);
        var named = new SynthesizedExtensionPropertySymbol(Type("Container"), [], [], getMethod: getter, name: "Explicit");
        Assert.Equal("Explicit", named.Name);
    }

    [Fact]
    public void AttachingAccessorsInvalidatesCachedNameAndType()
    {
        var first = Accessor("get_First", Type("FirstType"), []);
        var second = Accessor("get_Second", Type("SecondType"), []);
        var property = new SynthesizedExtensionPropertySymbol(Type("Container"), [], [], getMethod: first);
        Assert.Equal("First", property.Name);
        Assert.Same(first.ReturnType, property.Type);
        property.SetAccessors(second, null);
        Assert.Equal("Second", property.Name);
        Assert.Same(second.ReturnType, property.Type);
    }

    [Fact]
    public void AccessorlessRecoveryRetainsDeclaredTypeAndName()
    {
        var type = Type("Known");
        var property = new SynthesizedExtensionPropertySymbol(Type("Container"), [], [], name: "KnownName", declaredType: type);
        Assert.Same(type, property.Type);
        Assert.Equal("KnownName", property.Name);
        Assert.Equal(Accessibility.NotApplicable, property.DeclaredAccessibility);
        Assert.Empty(property.Parameters);
        var constructed = new ConstructedExtensionPropertySymbol(property, null, null);
        Assert.Same(type, constructed.Type);
        Assert.Equal("KnownName", constructed.Name);
        var rebound = property.Construct();
        Assert.Same(type, rebound.Type);
        Assert.Same(property, rebound.OriginalDefinition);
    }

    [Fact]
    public void ConstructionPreservesDefinitionAndDocumentationProvider()
    {
        var getter = Accessor("get_Value", Type("T"), []);
        var closedGetter = Accessor("get_Value", Type("Closed"), []);
        Set(getter, "Construct", closedGetter);
        var calls = 0;
        Symbol? definitionHolder = null;
        var definition = new SynthesizedExtensionPropertySymbol(Type("Container"), [], [], getMethod: getter,
            documentationProvider: symbol => { Assert.Same(definitionHolder, symbol); calls++; return null; });
        definitionHolder = definition;
        var constructed = definition.Construct(Type("Closed"));
        Assert.Same(definition, constructed.OriginalDefinition);
        Assert.Same(closedGetter, constructed.GetMethod);
        Assert.Same(closedGetter.ReturnType, constructed.Type);
        Assert.Null(constructed.GetDocumentationComment());
        Assert.Equal(1, calls);
    }

    private static NamedTypeSymbol Type(string name) => Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);

    private static ParameterSymbol Parameter(string name, TypeSymbol type)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_Type", type);
        return parameter;
    }

    private static MethodSymbol Accessor(string name, TypeSymbol returnType, ImmutableArray<ParameterSymbol> parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ReturnType", returnType);
        Set(method, "get_Parameters", parameters);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        return method;
    }
}
