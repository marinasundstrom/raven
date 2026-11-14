using System.Collections.Immutable;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationCollectionContractTests
{
    [Fact]
    public void TraversesNamespacesAndNestedTypesInDeclarationOrderAndSkipsAccessors()
    {
        var root = Namespace("", true);
        var ns = Namespace("Example", false);
        var type = Type("Outer", ns);
        var nested = Type("Inner", ns, type);
        var method = Member<MethodSymbol>(SymbolKind.Method, "Run", type);
        Set(method, "get_AssociatedSymbol", null);
        Set(method, "get_IsConstructor", false);
        Set(method, "get_Arity", 0);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var property = Member<PropertySymbol>(SymbolKind.Property, "Name", type);
        Set(property, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var accessor = Member<MethodSymbol>(SymbolKind.Method, "get_Name", type);
        Set(accessor, "get_AssociatedSymbol", property);
        var field = Member<FieldSymbol>(SymbolKind.Field, "Value", type);
        var ev = Member<EventSymbol>(SymbolKind.Event, "Changed", type);
        var local = Documented(Make<LocalSymbol>(SymbolKind.Local, "ignored"));
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(method, property, accessor, field, ev, local, nested));
        Set(ns, "GetMembers", ImmutableArray.Create<Symbol>(type));
        Set(root, "GetMembers", ImmutableArray.Create<Symbol>(ns));
        var ids = ExternalDocumentationEmitter.Collect(root, []).Select(e => e.MemberId).ToArray();
        Assert.Equal(new[] { "N:Example", "T:Example.Outer", "M:Example.Outer.Run", "P:Example.Outer.Name",
            "F:Example.Outer.Value", "E:Example.Outer.Changed", "T:Example.Outer.Inner" }, ids);
    }

    [Theory]
    [InlineData(true, 3)]
    [InlineData(false, 2)]
    public void FilteringRetainsXmlLookingMarkdownAndDoesNotReserveSkippedIds(bool includeMarkdown, int expected)
    {
        var root = Namespace("", true);
        var plain = Type("Plain", root, content: "Markdown text");
        var xmlLike = Type("XmlLike", root, content: "  <summary>Markup</summary>");
        var xml = Type("Xml", root, content: "<summary>XML</summary>", format: DocumentationFormat.Xml);
        var empty = Type("Plain", root, content: " ");
        var missing = Type("Missing", root);
        Set(missing, "GetDocumentationComment", null);
        var implicitType = Type("Implicit", root);
        Set(implicitType, "get_IsImplicitlyDeclared", true);
        Set(root, "GetMembers", ImmutableArray.Create<Symbol>(empty, missing, implicitType, plain, xmlLike, xml));
        var entries = ExternalDocumentationEmitter.Collect(root, [], includeMarkdown).ToArray();
        Assert.Equal(expected, entries.Length);
        Assert.Equal(includeMarkdown ? new[] { "T:Plain", "T:XmlLike", "T:Xml" } : new[] { "T:XmlLike", "T:Xml" },
            entries.Select(e => e.MemberId));
    }

    [Fact]
    public void SourceEntriesWinDuplicatesAcrossAdditionalSymbolsUsingOrdinalIds()
    {
        var root = Namespace("", true);
        var source = Type("Widget", root, content: "First");
        Set(root, "GetMembers", ImmutableArray.Create<Symbol>(source));
        var duplicate = Type("Widget", root, content: "Second");
        var differentCase = Type("widget", root, content: "Lowercase");
        var entries = ExternalDocumentationEmitter.Collect(root, [duplicate, differentCase, differentCase]).ToArray();
        Assert.Equal(new[] { "T:Widget", "T:widget" }, entries.Select(e => e.MemberId));
        Assert.Equal("First", entries[0].Comment.Content);
    }

    [Fact]
    public void AdditionalMacroSymbolsAreCollectedAndUnsupportedSymbolsIgnored()
    {
        var root = Namespace("", true);
        var macro = Documented(Make<MacroDeclarationSymbol>(SymbolKind.Macro, "Render"));
        Set(macro, "get_ContainingNamespace", root);
        Set(macro, "get_Arity", 0);
        Set(macro, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        var unsupported = Documented(Make<LocalSymbol>(SymbolKind.Local, "ignored"));
        var entries = ExternalDocumentationEmitter.Collect(root, [unsupported, macro]).ToArray();
        Assert.Equal("M:Render", Assert.Single(entries).MemberId);
    }

    [Fact]
    public void ImplicitContainersDoNotHideDocumentedChildren()
    {
        var root = Namespace("", true);
        var carrier = Type("Carrier", root);
        Set(carrier, "get_IsImplicitlyDeclared", true);
        var child = Type("Child", root, carrier);
        Set(carrier, "GetMembers", ImmutableArray.Create<Symbol>(child));
        Set(root, "GetMembers", ImmutableArray.Create<Symbol>(carrier));
        Assert.Equal("T:Carrier.Child", Assert.Single(ExternalDocumentationEmitter.Collect(root, [])).MemberId);
    }

    [Fact]
    public void CollectionIsLazyAndRepeatedEnumerationHasIndependentDuplicateState()
    {
        var trace = new List<string>();
        var root = Namespace("", true);
        var first = Type("First", root);
        Set(root, "GetMembers", (Func<object?[]?, object?>)(_ => { trace.Add("source"); return ImmutableArray.Create<Symbol>(first); }));
        var entries = ExternalDocumentationEmitter.Collect(root, Additional(trace, Type("Second", root)));
        Assert.Empty(trace);
        using (var iterator = entries.GetEnumerator())
        {
            Assert.True(iterator.MoveNext());
            Assert.Equal("T:First", iterator.Current.MemberId);
            Assert.Equal(new[] { "source" }, trace);
            Assert.True(iterator.MoveNext());
            Assert.Equal("T:Second", iterator.Current.MemberId);
            Assert.Equal(new[] { "source", "additional" }, trace);
            Assert.False(iterator.MoveNext());
        }
        Assert.Equal(new[] { "T:First", "T:Second" }, entries.Select(e => e.MemberId));
    }

    private static IEnumerable<Symbol> Additional(List<string> trace, Symbol symbol)
    {
        trace.Add("additional");
        yield return symbol;
    }

    private static T Documented<T>(T symbol, string content = "Docs", DocumentationFormat format = DocumentationFormat.Markdown) where T : class, Symbol
    {
        Set(symbol, "get_IsImplicitlyDeclared", false);
        Set(symbol, "GetDocumentationComment", DocumentationComment.Create(format, content));
        return symbol;
    }

    private static NamespaceSymbol Namespace(string name, bool global)
    {
        var symbol = Documented(Make<NamespaceSymbol>(SymbolKind.Namespace, name));
        Set(symbol, "get_IsGlobalNamespace", global);
        Set(symbol, "ToMetadataName", name);
        Set(symbol, "GetMembers", ImmutableArray<Symbol>.Empty);
        return symbol;
    }

    private static NamedTypeSymbol Type(string name, NamespaceSymbol ns, NamedTypeSymbol? owner = null,
        string content = "Docs", DocumentationFormat format = DocumentationFormat.Markdown)
    {
        var symbol = Documented(Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class), content, format);
        Set(symbol, "get_ContainingNamespace", ns);
        Set(symbol, "get_ContainingType", owner);
        Set(symbol, "GetMembers", ImmutableArray<Symbol>.Empty);
        return symbol;
    }

    private static T Member<T>(SymbolKind kind, string name, NamedTypeSymbol owner) where T : class, Symbol
    {
        var symbol = Documented(Make<T>(kind, name));
        Set(symbol, "get_ContainingType", owner);
        return symbol;
    }
}
