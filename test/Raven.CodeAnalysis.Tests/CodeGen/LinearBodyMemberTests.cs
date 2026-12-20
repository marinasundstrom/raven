using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearBodyMemberTests
{
    private readonly MethodSymbol _source = Make<MethodSymbol>(SymbolKind.Method, "Caller");
    private readonly LoweringContext _context = Make<LoweringContext>(SymbolKind.Assembly, "Context");

    [Theory]
    [InlineData(true, true, true)]
    [InlineData(true, false, false)]
    [InlineData(false, true, false)]
    public void GenericArgumentsOnBothMethodAndOwnerRequireSupport(bool methodSupported, bool ownerSupported, bool expected)
    {
        var integer = Primitive(SpecialType.System_Int32);
        var text = Primitive(SpecialType.System_String);
        var owner = Named("App", "Container");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Map");
        Set(method, "get_ContainingType", owner);
        Set(method, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(methodSupported ? integer : text));
        Set(owner, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(ownerSupported ? integer : text));

        Assert.Equal(expected, Members(new([EmissionPrimitiveType.Int32], [])).SupportsTypeArguments(method));
        Assert.True(Members(null).SupportsTypeArguments(method));
    }

    [Theory]
    [InlineData(false, false, false, false)]
    [InlineData(false, true, false, true)]
    [InlineData(true, false, false, false)]
    [InlineData(true, true, false, false)]
    [InlineData(true, true, true, true)]
    public void ConstructedFieldAndStaticStorageAreIndependent(bool isStatic, bool constructed, bool statics, bool expected)
    {
        var owner = Named("App", "Container");
        Set(owner, "get_Arity", 1);
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_ContainingType", owner);
        Set(field, "get_IsStatic", isStatic);
        Set(field, "get_Type", Primitive(SpecialType.System_Int32));
        var members = Members(new([EmissionPrimitiveType.Int32], [],
            allowsConstructedFieldReferences: constructed, allowsStaticFields: statics));

        Assert.Equal(expected, members.SupportsField(field));
        Set(_source, "get_ContainingType", owner);
        Assert.Equal(!isStatic || statics, members.SupportsField(field));
        Assert.Equal(!isStatic, Members(null).SupportsField(field));
    }

    [Theory]
    [InlineData(true, RefKind.None, true)]
    [InlineData(false, RefKind.None, false)]
    [InlineData(true, RefKind.Ref, false)]
    public void ObjectEqualityRequiresTheVirtualValueParameterContract(bool enabled, RefKind refKind, bool expected)
    {
        var root = Primitive(SpecialType.System_Object);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Equals");
        Set(method, "get_ContainingType", root);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsVirtual", true);
        Set(method, "get_IsAbstract", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_DeclaredAccessibility", Accessibility.Public);
        Set(method, "get_ReturnType", Primitive(SpecialType.System_Boolean));
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "other");
        Set(parameter, "get_RefKind", refKind);
        Set(parameter, "get_Type", root);
        Set(method, "get_Parameters", ImmutableArray.Create(parameter));
        var members = Members(new([], [], enabled ? [EmissionDeclarationKind.ReferenceObjectOverride] : []));

        Assert.Equal(expected, members.SupportsObjectEqualsCall(method));
        Set(method, "get_IsVirtual", false);
        Assert.False(members.SupportsObjectEqualsCall(method));
    }

    private LinearBodyMembers Members(EmissionCapabilities? capabilities) =>
        new(_source, new LinearBodyTypes(_context, capabilities));

    private static NamedTypeSymbol Primitive(SpecialType specialType)
    {
        var type = Named("Core", specialType.ToString());
        Set(type, "get_SpecialType", specialType);
        Set(type, "get_IsNullable", false);
        return type;
    }
}
