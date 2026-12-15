using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Context = Raven.CodeAnalysis.QualifiedNameBindingServices;
using Lookup = Raven.CodeAnalysis.NamedTypeLookupResult;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class QualifiedNameBindingTests
{
    [Fact]
    public void NamespaceLookupSelectsCanonicalMetadataBeforeProbingAnOwner()
    {
        var context = Services();
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Library");
        var canonical = Definition("Library.Box", 1);
        Set(context, "LookupNamespace", scope);
        Set(context, "GetNamespaceMembers", ImmutableArray.Create<Symbol>(Definition("Library.Box"), Definition("Library.Box`1", 1)));
        Set(context, "LookupMetadataDefinition", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal("Library.Box`1", args![0]);
            return canonical;
        }));

        var result = BindQualifiedName(Parse("Library.Box<>"), context);
        Assert.Same(canonical, result.ResolvedType);
        Assert.Same(canonical, result.ResolvedNamedDefinition);
    }

    [Fact]
    public void NamespaceSourceMemberSkipsMetadataLookup()
    {
        var context = Services();
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Library");
        var source = new SourceNamedTypeSymbol("Box", null, TypeKind.Class, scope, null, scope, [], [], isStatic: true);
        Set(context, "LookupNamespace", scope);
        Set(context, "GetNamespaceMembers", ImmutableArray.Create<Symbol>(source));
        Assert.Same(source, BindQualifiedName(Parse("Library.Box"), context).ResolvedType);
    }

    [Theory]
    [InlineData("Owner.Item", 0)]
    [InlineData("Owner.Item<>", 1)]
    public void NestedLookupReadsMembersOnceAndRetainsSelectedIdentity(string name, int arity)
    {
        var selected = Definition("Item", arity);
        var context = Nested(Definition("Item", 2), Make<MethodSymbol>(SymbolKind.Method, "Item"), selected);
        var result = BindQualifiedName(Parse(name), context);
        Assert.Same(selected, result.ResolvedNamedDefinition);
        Assert.Same(selected, result.ResolvedType);
    }

    [Fact]
    public void NestedAmbiguityReportsOnlyMatchingDefinitionsInOrder()
    {
        var first = Definition("Item");
        var second = Definition("Item");
        var third = Definition("Item");
        var context = Nested(first, Definition("Item", 1), second, third);
        var result = BindQualifiedName(Parse("Owner.Item"), context);
        Assert.True(result.IsAmbiguous);
        Assert.Equal(new[] { first, second, third }, result.AmbiguousCandidates);
        Assert.Equal(result.AmbiguousCandidates, Assert.Single(result.Issues).Candidates);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyUniqueMismatchesSupplyAnExpectedArity(bool unique)
    {
        var wrong = Definition("Item", 1);
        var context = unique ? Nested(wrong) : Nested(wrong, Definition("Item", 2));
        var syntax = Parse("Owner.Item");
        var result = BindQualifiedName(syntax, context);
        Assert.Equal(TypeResolutionFailureKind.ArityMismatch, Assert.Single(result.FailureKinds));
        Assert.Same(syntax, Assert.Single(result.Issues).Syntax);
        Assert.Same(unique ? wrong : null, result.ResolvedNamedDefinition);
    }

    [Fact]
    public void QualifiedFallbackRejectsAnUnappliedGenericDefinition()
    {
        var context = Nested();
        var definition = Definition("Item", 1);
        Set(context, "LookupQualifiedType", new Lookup([definition]));
        var result = BindQualifiedName(Parse("Library.Item"), context);
        Assert.Equal(TypeResolutionFailureKind.ArityMismatch, Assert.Single(result.FailureKinds));
        Assert.Same(definition, result.ResolvedNamedDefinition);
    }

    [Fact]
    public void QualifiedFallbackUsesLogicalSegmentsAndWrittenArity()
    {
        var context = Nested();
        var definition = Definition("Item", 2);
        Set(context, "LookupQualifiedType", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal(new[] { "My library", "Item" }, (string[])args![0]!);
            Assert.Equal(2, args[1]);
            return new Lookup([definition]);
        }));

        var result = BindQualifiedName(Parse("`My library`.Item<,>"), context);
        Assert.Same(definition, result.ResolvedType);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyDirectCasesMayUseAnOpenSealedRootAsQualifier(bool direct)
    {
        var context = Services();
        var root = Definition("Root", 1);
        var member = Definition("Item");
        Set(root, "get_IsSealedHierarchy", true);
        Set(root, "GetMembers", ImmutableArray.Create<Symbol>(member));
        Set(member, "get_BaseType", direct ? root : null);
        Set(member, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        var failure = new ResolveTypeResult
        {
            Failed = true,
            ResolvedType = context.ErrorTypeSymbol,
            ResolvedNamedDefinition = root,
            FailureKinds = [TypeResolutionFailureKind.ArityMismatch]
        };
        Set(context, "Resolve", failure);
        Set(context, "LookupQualifiedType", new Func<object?[]?, object?>(args =>
            new Lookup([((string[])args![0]!).Length == 1 ? root : member])));
        var result = BindQualifiedName(Parse("Root.Item"), context);
        if (direct)
            Assert.Same(member, result.ResolvedType);
        else
            Assert.Same(failure, result);
    }

    private static Context Services()
    {
        var context = Make<Context>(SymbolKind.Assembly, "Binder");
        Set(context, "get_ErrorTypeSymbol", Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        Set(context, "LookupNamespace", null);
        return context;
    }

    private static Context Nested(params Symbol[] members)
    {
        var context = Services();
        var owner = Definition("Owner");
        Set(owner, "GetMembers", members.ToImmutableArray());
        ((IdentityProxy)owner).ReadOnce.Add("GetMembers");
        Set(context, "Resolve", new ResolveTypeResult { ResolvedType = owner });
        return context;
    }

    private static NamedTypeSymbol Definition(string name, int arity = 0)
    {
        var type = Named("Library", name);
        Set(type, "get_Arity", arity);
        Set(type, "get_ConstructedFrom", null);
        return type;
    }

    private static QualifiedNameSyntax Parse(string source)
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(source))), true);
        var syntax = Assert.IsType<QualifiedNameSyntax>(parser.ParseTypeName().CreateRed());
        Assert.Empty(parser.Diagnostics);
        return syntax;
    }
}
