using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyUnionStorageTests
{
    private readonly Symbol _root = Make<Symbol>(SymbolKind.Namespace, "Root");
    private readonly NamedTypeSymbol _base = Make<NamedTypeSymbol>(SymbolKind.Type, "ValueType", TypeKind.Class);
    private readonly NamedTypeSymbol _unit = Make<NamedTypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
    private readonly BinaryOperatorServices _services = Make<BinaryOperatorServices>(SymbolKind.Namespace, "Services");

    public SynthesizedBodyUnionStorageTests()
    {
        Set(_services, "GetSpecialType", _unit);
        Set(_services, "ClassifyConversion", new Conversion(isImplicit: true, isIdentity: true));
    }

    [Fact]
    public void CarrierInitializesInactiveFieldsAndUsesItsOwnSlotForAnotherUnionsCase()
    {
        var outer = Union("Outer");
        var inner = Union("Inner");
        var nested = Case(inner, "Item", 0);
        var tag = Field(outer, "<Tag>", Make<NamedTypeSymbol>(SymbolKind.Type, "Byte", TypeKind.Struct));
        var inactive = Field(outer, "<InnerPayload>", inner);
        var selected = Field(outer, "<ItemPayload>", nested);
        Field(outer, "Static", inner, isStatic: true);
        outer.SetDiscriminatorField(tag);
        outer.SetPayloadFields([inactive, selected]);
        var input = Input("value", nested);
        var method = Method(outer, input);
        var statements = SynthesizedMethodBodyFactory.CreateUnionCarrierConstructorBody(_services, method, outer)
            .Statements.ToArray();

        Assert.Equal(6, statements.Length);
        Assert.Same(outer, SynthesizedMethodBodyFactory.TryGetSourceDiscriminatedUnionDefinition(outer));
        var fields = new[] { tag, inactive, selected };
        for (var index = 0; index < fields.Length; index++)
        {
            var assignment = Assignment(statements[index]);
            Assert.Same(fields[index], assignment.Field);
            Assert.Same(fields[index].Type, Assert.IsType<BoundDefaultValueExpression>(assignment.Right).Type);
        }
        var discriminant = Assignment(statements[3]);
        Assert.Same(tag, discriminant.Field);
        Assert.Equal((byte)2, Assert.IsType<BoundLiteralExpression>(discriminant.Right).Value);
        var payload = Assignment(statements[4]);
        Assert.Same(selected, payload.Field);
        var conversion = Assert.IsType<BoundConversionExpression>(payload.Right);
        Assert.Same(input, Assert.IsType<BoundParameterAccess>(conversion.Expression).Parameter);
        Assert.Null(Assert.IsType<BoundReturnStatement>(statements[5]).Expression);
    }

    [Fact]
    public void OwnCaseUsesDeclaredOrdinalEvenWhenOnlyItsFieldIsAvailable()
    {
        var owner = Union("Choice");
        var item = Case(owner, "Item", 3);
        var payload = Field(owner, "<ItemPayload>", item);
        Assert.Same(payload, SynthesizedMethodBodyFactory.FindUnionPayload(owner, item, out var ordinal));
        Assert.Equal(3, ordinal);
        Assert.Null(SynthesizedMethodBodyFactory.FindUnionPayload(owner, Union("Other"), out var missing));
        Assert.Equal(-1, missing);
    }

    [Fact]
    public void CaseConstructorAndGetterShareStorageAndSkipByRefInputs()
    {
        var owner = Case(Union("Choice"), "Item", 0);
        var input = Input("value", _unit);
        var storage = Field(owner, "<value>k__BackingField", _unit);
        Field(owner, "<ignored>k__BackingField", _unit);
        var method = Method(owner, Input("ignored", _unit, RefKind.Ref), input);
        var body = SynthesizedMethodBodyFactory.CreateUnionCaseConstructorBody(_services, method);
        Assert.Collection(body.Statements,
            statement => Assert.Same(storage, Assignment(statement).Field),
            statement => Assert.Null(Assert.IsType<BoundReturnStatement>(statement).Expression));
        var property = new SourcePropertySymbol("Value", _unit, owner, owner, null, [], []);
        property.SetBackingField(storage);
        var getter = Method(owner);
        Set(getter, "get_ContainingSymbol", property);
        Assert.Same(owner, SynthesizedMethodBodyFactory.TryGetUnionCaseType(owner));
        Assert.Same(property, SynthesizedMethodBodyFactory.TryGetSynthesizableUnionCaseProperty(getter));
        var read = SynthesizedMethodBodyFactory.CreateUnionCasePropertyGetterBody(getter, property);
        var result = Assert.IsType<BoundReturnStatement>(Assert.Single(read.Statements));
        Assert.Same(storage, Assert.IsType<BoundFieldAccess>(result.Expression).Field);
    }

    [Fact]
    public void StoredTagReservesZeroAndChecksOverflow()
    {
        Assert.Equal((byte)1, SynthesizedMethodBodyFactory.GetStoredUnionTag(0));
        Assert.Equal(byte.MaxValue, SynthesizedMethodBodyFactory.GetStoredUnionTag(254));
        Assert.Throws<OverflowException>(() => SynthesizedMethodBodyFactory.GetStoredUnionTag(255));
    }

    private SourceUnionSymbol Union(string name)
        => new(name, _base, TypeKind.Struct, _root, null, null, [], [], Accessibility.Public);

    private SourceUnionCaseTypeSymbol Case(SourceUnionSymbol owner, string name, int ordinal)
        => new(name, ordinal, owner, owner, _base, TypeKind.Struct, owner, owner, null, [], [], Accessibility.Public);

    private static SourceFieldSymbol Field(SourceNamedTypeSymbol owner, string name, TypeSymbol type, bool isStatic = false)
        => new(name, type, isStatic, false, false, null, owner, owner, null, [], []);

    private static ParameterSymbol Input(string name, TypeSymbol type, RefKind kind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", kind);
        return parameter;
    }

    private static MethodSymbol Method(NamedTypeSymbol owner, params ParameterSymbol[] inputs)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(method, "get_ContainingType", owner);
        Set(method, "get_Parameters", inputs.ToImmutableArray());
        return method;
    }

    private static BoundFieldAssignmentExpression Assignment(BoundStatement statement)
        => Assert.IsType<BoundFieldAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);
}
