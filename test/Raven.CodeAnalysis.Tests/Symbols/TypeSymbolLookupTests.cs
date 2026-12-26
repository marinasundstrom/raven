using System.Collections.Immutable;
using System.Runtime.CompilerServices;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Flags = Raven.CodeAnalysis.TypeSymbolLookupExtensions.MemberLookupFlags;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class TypeSymbolLookupTests
{
    [Fact]
    public void SignatureSearchReadsEachCandidateOnceAndStopsAtFirstExactMatch()
    {
        var item = Named("Core", "Item");
        var other = Named("Core", "Other");
        var exact = Method(item, item);
        var parent = Owner(null, Method(other, item), Method(item), Method(item, other), exact, Method(item, item));
        var child = Owner(parent, item);

        Assert.Same(exact, child.GetMethodRecursive("Map", item, [item]));
    }

    [Theory]
    [InlineData(Flags.Methods, SymbolKind.Method)]
    [InlineData(Flags.Properties, SymbolKind.Property)]
    [InlineData(Flags.Fields, SymbolKind.Field)]
    [InlineData(Flags.Types, SymbolKind.Type)]
    [InlineData(Flags.Events, SymbolKind.Event)]
    public void BothSearchesFilterBeforeCallingThePredicate(Flags flags, SymbolKind kind)
    {
        var type = Owner(null, Make<MethodSymbol>(SymbolKind.Method, "Map"),
            Make<PropertySymbol>(SymbolKind.Property, "Map"), Make<FieldSymbol>(SymbolKind.Field, "Map"),
            Named("Core", "Map"), Make<EventSymbol>(SymbolKind.Event, "Map"));
        Set(type, "get_BaseType", (Func<object?[]?, object?>)(_ => throw new InvalidOperationException()));
        var calls = 0;
        bool Accept(Symbol member)
        {
            Assert.Equal(kind, member.Kind);
            calls++;
            return false;
        }
        Assert.Equal(kind, type.GetFirstMemberRecursive("Map", flags)!.Kind);
        Assert.Null(type.GetFirstMemberRecursive("Map", flags, Accept));
        Assert.Empty(type.GetMembersRecursive(flags, Accept));
        Assert.Equal(2, calls);
    }

    [Fact]
    public void EnumerationIsLazyAndDistinctAcrossBaseTypes()
    {
        var first = Make<EventSymbol>(SymbolKind.Event, "First");
        var second = Make<EventSymbol>(SymbolKind.Event, "Second");
        var type = Owner(Owner(null, first, second), first);
        var reads = 0;
        var members = type.GetMembersRecursive(predicate: _ =>
        {
            reads++;
            return true;
        });
        Assert.Equal(0, reads);
        Assert.Equal(new Symbol[] { first, second }, members);
        Assert.Equal(3, reads);
        Assert.Equal(new Symbol[] { first, second }, members);
        Assert.Equal(6, reads);
        Assert.Same(first, Assert.Single(type.GetMembersRecursive(Flags.None)));
        Assert.Same(second, type.GetFirstMemberRecursive("Map", Flags.IncludeBaseTypes, m => m != first));
    }

    [Fact]
    public void PublicExtensionMetadataKeepsDefaultArguments()
    {
        foreach (var name in new[] { "GetMembersRecursive", "GetFirstMemberRecursive" })
        {
            var method = typeof(TypeSymbolLookupExtensions).GetMethod(name)!;
            Assert.True(method.IsDefined(typeof(ExtensionAttribute), false));
            var parameters = method.GetParameters();
            Assert.Equal(Flags.Default, parameters[^2].DefaultValue);
            Assert.True(parameters[^1].HasDefaultValue);
            Assert.Null(parameters[^1].DefaultValue);
        }
    }

    private static NamedTypeSymbol Owner(NamedTypeSymbol? parent, params Symbol[] members)
    {
        var type = Named("Core", "Owner");
        Set(type, "get_BaseType", parent);
        Set(type, "GetMembers", members.ToImmutableArray());
        return type;
    }

    private static MethodSymbol Method(TypeSymbol result, params TypeSymbol[] types)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Map");
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", types.Select(type =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(parameter, "get_Type", type);
            return parameter;
        }).ToImmutableArray());
        ((IdentityProxy)(object)method).ReadOnce.Add("get_Parameters");
        return method;
    }
}
