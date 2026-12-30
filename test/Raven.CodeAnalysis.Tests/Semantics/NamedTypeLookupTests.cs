using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class NamedTypeLookupTests
{
    [Theory]
    [InlineData(0, "Example.Box")]
    [InlineData(2, "Example.Box`2")]
    public void MetadataFallbackUsesExactName(int arity, string expected)
    {
        var type = Definition(expected, arity);
        var services = Services();
        Set(services, "GetTypeByMetadataName", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal(expected, args![0]);
            return type;
        }));
        Assert.Same(type, NamedTypeLookup.Find(services, ["Example", "Box"], [], arity).Definition);
    }

    [Fact]
    public void SuppressedCompletionUsesOnlyReferenceLookupAndMetadataNamespaceName()
    {
        var services = Services();
        Set(services, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", true);
        Set(services, "GetTypeByMetadataName", new Func<object?[]?, object?>(_ => throw new InvalidOperationException()));
        var type = Definition("Example.Box");
        Set(services, "TryGetMetadataReferenceTypeByMetadataName", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal("Example.Box", args![0]);
            return type;
        }));
        var scope = Scope();
        Assert.Same(type, NamedTypeLookup.Find(services, ["Box"], [scope], 0).Definition);
    }

    [Fact]
    public void OpenTerminalPrefersNonGenericAndExactAritySelectsGeneric()
    {
        var plain = Definition("Example.Box");
        var generic = Definition("Example.Box`1", 1);
        var services = Services();
        Assert.Same(plain, NamedTypeLookup.Find(services, ["Box"], [Scope(generic, plain)]).Definition);
        Assert.Same(generic, NamedTypeLookup.Find(services, ["Box"], [Scope(plain, generic)], 1).Definition);
        Assert.Same(generic, NamedTypeLookup.Find(services, ["Box"], [Scope(generic)]).Definition);
    }

    [Fact]
    public void OpenTerminalPrefersMatchingArityAcrossScopesWithoutHidingAmbiguity()
    {
        var generic = Definition("Example.Box`1", 1);
        var left = Definition("Example.Box", assembly: "Left");
        var right = Definition("Example.Box", assembly: "Right");
        var services = Services();
        Assert.Same(generic, NamedTypeLookup.Find(services, ["Box"], [Scope(generic)]).Definition);
        Assert.Same(left, NamedTypeLookup.Find(services, ["Box"], [Scope(generic), Scope(left)]).Definition);
        Assert.Same(left, NamedTypeLookup.Find(services, ["Box"], [Scope(left), Scope(generic)]).Definition);
        var result = NamedTypeLookup.Find(services, ["Box"], [Scope(generic), Scope(left), Scope(right), Scope(generic)]);
        Assert.True(result.IsAmbiguous);
        Assert.Equal(new[] { left, right }, result.Candidates);
    }

    [Fact]
    public void DistinctSameScopeCandidatesSurviveRepeatedImportsInOrder()
    {
        var left = Definition("Example.Box", assembly: "Left");
        var right = Definition("Example.Box", assembly: "Right");
        var result = NamedTypeLookup.Find(Services(), ["Box"], [Scope(left, right), Scope(left)]);
        Assert.Null(result.Definition);
        Assert.True(result.IsAmbiguous);
        Assert.Collection(result.Candidates, item => Assert.Same(left, item), item => Assert.Same(right, item));
    }

    [Fact]
    public void NamespaceContinuationWinsAndTerminalArityDoesNotFilterOuterType()
    {
        var inner = Definition("Example.Outer+Inner`1", 1);
        var outer = Definition("Example.Outer");
        Set(outer, "GetMembers", ImmutableArray.Create<Symbol>(inner));
        var child = Scope(outer);
        var root = Scope(Definition("Example"), child);
        var result = NamedTypeLookup.Find(Services(), ["Example", "Outer", "Inner"], [root], 1);
        Assert.Same(inner, result.Definition);
    }

    [Fact]
    public void SourceShadowsBootstrapDefinitionWithoutReenteringCompletion()
    {
        var services = Services();
        Set(services, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", true);
        var root = new SourceNamespaceSymbol("", Make<Symbol>(SymbolKind.Assembly, "Source"), null, [], []);
        var ns = new SourceNamespaceSymbol("Example", root, root, [], []);
        var source = new SourceNamedTypeSymbol("Box", null, TypeKind.Class, ns, null, ns, [], [], isStatic: true);
        var scope = Scope(Definition("Example.Box"), source);
        Assert.Same(source, NamedTypeLookup.Find(services, ["Box"], [scope]).Definition);
    }

    [Fact]
    public void EmptyPathDoesNotProbeScopesOrMetadata()
    {
        var services = Make<CompilationLookupServices>(SymbolKind.Assembly, "Unused");
        Assert.Empty(NamedTypeLookup.Find(services, [], [Scope()]).Candidates);
    }

    private static CompilationLookupServices Services()
    {
        var services = Make<CompilationLookupServices>(SymbolKind.Assembly, "Compilation");
        Set(services, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", false);
        Set(services, "GetTypeByMetadataName", null);
        return services;
    }

    private static NamedTypeSymbol Definition(string name, int arity = 0, string assembly = "Library")
    {
        var type = Named(assembly, name);
        Set(type, "get_Arity", arity);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_UnderlyingSymbol", type);
        return type;
    }

    private static NamespaceSymbol Scope(params Symbol[] members)
    {
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        Set(scope, "get_IsGlobalNamespace", false);
        Set(scope, "ToMetadataName", "Example");
        Set(scope, "LookupNamespace", null);
        Set(scope, "GetMembers", members.ToImmutableArray());
        ((IdentityProxy)scope).ReadOnce.Add("GetMembers");
        return scope;
    }
}
