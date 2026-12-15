using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class NamespaceMemberLookupTests
{
    [Theory]
    [InlineData("TopLevel", true)]
    [InlineData("Core.TopLevelAttribute", true)]
    [InlineData("Other.TopLevel", true)]
    [InlineData("TopLevelExtra", false)]
    [InlineData("toplevel", false)]
    public void SourceClassificationUsesTheSimpleAttributeName(string attribute, bool expected)
    {
        var tree = SyntaxTree.ParseText($"[Marker, {attribute}] class Example {{}}");
        Assert.Empty(tree.GetDiagnostics());
        var type = Named("Lib", "Example");
        Set(type, "get_DeclaringSyntaxReferences", ImmutableArray.Create(tree.GetRoot().Members.Single().GetReference()));

        Assert.Equal(expected, NamespaceMemberLookup.IsContainer(type));
    }

    [Theory]
    [InlineData(null)]
    [InlineData("Shared")]
    [InlineData("Promoted")]
    [InlineData("Missing")]
    public void DirectConstantsPrecedeStaticProviderMembersAndKeepTheirIdentity(string? name)
    {
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        Set(ns, "get_ContainingAssembly", null);
        var type = Named("Lib", "Number");
        var container = new Container(ns, "Helpers", true);
        var ordinary = new Container(ns, "Ordinary", false);
        var direct = new SourceFieldSymbol("Shared", type, true, false, true, 1, ns, null, ns, [], []);
        var mutable = new SourceFieldSymbol("Mutable", type, true, true, false, null, ns, null, ns, [], []);
        _ = new SourceFieldSymbol("Shared", type, true, false, true, 2, container, container, ns, [], []);
        var promoted = new SourceFieldSymbol("Promoted", type, true, false, false, null, container, container, ns, [], []);
        _ = new SourceFieldSymbol("Instance", type, false, false, false, null, container, container, ns, [], []);
        _ = new SourceFieldSymbol("Hidden", type, true, false, true, 3, ordinary, ordinary, ns, [], []);
        ImmutableArray<Symbol> members = [container, ordinary, direct, mutable, container];
        var enumerations = 0;
        Set(ns, "GetMembers", (Func<object?[]?, object?>)(arguments =>
        {
            if (arguments is { Length: 1 })
                return members.Where(member => member.Name == (string?)arguments[0]).ToImmutableArray();

            enumerations++;
            return members;
        }));

        var result = NamespaceMemberLookup.Lookup(ns, null, name);

        var expected = new[] { direct, promoted }.Where(field => name is null || field.Name == name).ToArray();
        Assert.Equal(1, enumerations);
        Assert.Equal(expected.Length, result.Length);
        for (var i = 0; i < expected.Length; i++)
            Assert.Same(expected[i], result[i]);
    }

    internal sealed class Container(NamespaceSymbol owner, string name, bool promote)
        : SourceNamedTypeSymbol(name, null, TypeKind.Class, owner, null, owner, [], [], addAsMember: false),
          INamespaceMemberContainer
    {
        public bool IsNamespaceMemberContainer => promote;
        public override ImmutableArray<AttributeData> GetAttributes() => throw new InvalidOperationException();
    }
}
