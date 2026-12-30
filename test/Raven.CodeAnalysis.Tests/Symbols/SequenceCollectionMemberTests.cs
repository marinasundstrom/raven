using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SequenceCollectionMemberTests
{
    [Theory]
    [InlineData(TypeKind.Interface, true)]
    [InlineData(TypeKind.Class, false)]
    [InlineData(TypeKind.Struct, false)]
    public void InheritedInterfacePropertiesFollowDirectMembersOnlyForInterfaceShapes(TypeKind kind, bool inherits)
    {
        var direct = Make<PropertySymbol>(SymbolKind.Property, "Count");
        var inherited = Make<PropertySymbol>(SymbolKind.Property, "Count");
        var owner = Make<NamedTypeSymbol>(SymbolKind.Type, "Values", kind);
        var parent = Make<NamedTypeSymbol>(SymbolKind.Type, "Parent", TypeKind.Interface);
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(direct));
        Set(parent, "GetMembers", ImmutableArray.Create<Symbol>(inherited));
        Set(owner, "get_BaseType", null);
        Set(owner, "get_AllInterfaces", ImmutableArray.Create(parent));
        var result = SequenceCollectionMembers.GetProperties(owner, "Count").ToArray();
        Assert.Equal(inherits ? 2 : 1, result.Length);
        Assert.Same(direct, result[0]);
        if (inherits)
            Assert.Same(inherited, result[1]);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DerivedSequenceCombinesDirectAndInheritedMembers(bool directCount)
    {
        var count = Property("Count");
        var item = Property("Item");
        var ancestor = Collection(TypeKind.Class, directCount ? item : count);
        var parent = Collection(TypeKind.Class);
        Set(parent, "get_BaseType", ancestor);
        var owner = Collection(TypeKind.Class, directCount ? count : item);
        Set(owner, "get_BaseType", parent);

        var access = SequenceCollectionMembers.Resolve(owner);
        Assert.True(access.HasValue);
        Assert.Same(owner, access.Value.ReceiverType);
        Assert.Same(count.GetMethod, access.Value.LengthGetter);
        Assert.Same(item.GetMethod, access.Value.IndexerGetter);
    }

    [Fact]
    public void DirectSequenceMembersTakePrecedenceOverBaseMembers()
    {
        var count = Property("Count");
        var item = Property("Item");
        var owner = Collection(TypeKind.Class, count, item);
        Set(owner, "get_BaseType", Collection(TypeKind.Class, Property("Count"), Property("Item")));

        var access = SequenceCollectionMembers.Resolve(owner);
        Assert.True(access.HasValue);
        Assert.Same(count.GetMethod, access.Value.LengthGetter);
        Assert.Same(item.GetMethod, access.Value.IndexerGetter);
    }

    [Theory]
    [InlineData(TypeKind.Struct)]
    [InlineData(TypeKind.Class)]
    [InlineData(TypeKind.Interface)]
    public void DirectLengthAndIndexerTakePrecedence(TypeKind kind)
    {
        var length = Property("Length");
        var item = Property("Item");
        var owner = Collection(kind, Property("Count"), item, length);
        var access = SequenceCollectionMembers.Resolve(owner);
        Assert.True(access.HasValue);
        Assert.Same(owner, access.Value.ReceiverType);
        Assert.Same(length.GetMethod, access.Value.LengthGetter);
        Assert.Same(item.GetMethod, access.Value.IndexerGetter);
        Assert.Same(item.Type, access.Value.ElementType);
    }

    [Theory]
    [InlineData("Length", true)]
    [InlineData("Length", false)]
    [InlineData("Item", true)]
    [InlineData("Item", false)]
    public void NonPublicOrStaticGettersAreRejected(string member, bool isStatic)
    {
        var length = Property("Length");
        var item = Property("Item");
        var getter = (member == "Item" ? item : length).GetMethod!;
        Set(getter, "get_IsStatic", isStatic);
        Set(getter, "get_DeclaredAccessibility", isStatic ? Accessibility.Public : Accessibility.Private);
        Assert.Null(SequenceCollectionMembers.Resolve(Collection(TypeKind.Class, length, item)));
    }

    [Fact]
    public void IncompleteDirectShapeFallsBackToInheritedInterface()
    {
        var count = Property("Count");
        var parent = Collection(TypeKind.Interface, count);
        var list = Collection(TypeKind.Interface, Property("Item"));
        Set(list, "get_AllInterfaces", ImmutableArray.Create(parent));
        var owner = Collection(TypeKind.Struct, Property("Length"));
        Set(owner, "get_AllInterfaces", ImmutableArray.Create(list, parent));
        var access = SequenceCollectionMembers.Resolve(owner);
        Assert.True(access.HasValue);
        Assert.Same(list, access.Value.ReceiverType);
        Assert.Same(count.GetMethod, access.Value.LengthGetter);
    }

    private static NamedTypeSymbol Collection(TypeKind kind, params PropertySymbol[] properties)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, "Values", kind);
        Set(type, "GetMembers", new Func<object?[]?, object?>(args =>
            properties.Where(p => p.Name == (string)args![0]!).Cast<Symbol>().ToImmutableArray()));
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }

    private static PropertySymbol Property(string name)
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "int", TypeKind.Struct);
        Set(type, "get_SpecialType", SpecialType.System_Int32);
        var index = Make<ParameterSymbol>(SymbolKind.Parameter, "index");
        Set(index, "get_Type", type);
        var getter = Make<MethodSymbol>(SymbolKind.Method, "get_" + name);
        Set(getter, "get_IsStatic", false);
        Set(getter, "get_DeclaredAccessibility", Accessibility.Public);
        Set(getter, "get_ReturnType", type);
        var property = Make<PropertySymbol>(SymbolKind.Property, name);
        Set(property, "get_Type", type);
        Set(property, "get_Parameters", name == "Item" ? ImmutableArray.Create(index) : ImmutableArray<ParameterSymbol>.Empty);
        Set(property, "get_GetMethod", getter);
        return property;
    }
}
