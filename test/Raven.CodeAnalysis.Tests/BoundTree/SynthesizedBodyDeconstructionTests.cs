using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyDeconstructionTests
{
    private readonly NamedTypeSymbol _unit = Make<NamedTypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
    private readonly NamedTypeSymbol _item = Make<NamedTypeSymbol>(SymbolKind.Type, "Item", TypeKind.Struct);
    private readonly BinaryOperatorServices _services = Make<BinaryOperatorServices>(SymbolKind.Namespace, "Services");

    public SynthesizedBodyDeconstructionTests()
    {
        Set(_item, "get_IsValueType", true);
        Set(_unit, "get_SpecialType", SpecialType.System_Unit);
        Set(_services, "GetSpecialType", (Func<object?[]?, object?>)(args =>
        {
            Assert.Equal(SpecialType.System_Unit, args![0]);
            return _unit;
        }));
        Set(_services, "ClassifyConversion", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(_item, args![0]);
            Assert.Same(_item, args[1]);
            Assert.False((bool)args[2]!);
            return new Conversion(isImplicit: true, isIdentity: true);
        }));
    }

    [Fact]
    public void UnionDeconstructionUsesTheFilteredOutputSignature()
    {
        var owner = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Pair", TypeKind.Struct);
        Set(owner, "get_IsValueType", true);
        var input = Parameter("ignored", RefKind.Ref);
        var payload = Parameter("value", RefKind.None);
        Set(owner, "get_ConstructorParameters", ImmutableArray.Create(input, payload));
        var property = Property(owner, "Value");
        Set(owner, "GetMembers", (Func<object?[]?, object?>)(args =>
        {
            Assert.Equal("Value", args![0]);
            return ImmutableArray.Create<Symbol>(property);
        }));

        var output = Parameter("Value", RefKind.Out);
        var method = Method(owner, MethodKind.Ordinary, output);
        var body = SynthesizedMethodBodyFactory.CreateUnionCaseDeconstructBody(_services, method, owner);
        CheckOutput(body, output, property);
    }

    [Fact]
    public void UnreadableRecordPropertyDoesNotShiftTheNextOutput()
    {
        var owner = Make<NamedTypeSymbol>(SymbolKind.Type, "Record", TypeKind.Class);
        Set(owner, "get_IsValueType", false);
        Set(owner, "GetMembers", ImmutableArray<Symbol>.Empty);
        var missing = new SourcePropertySymbol("First", _item, owner, owner, null, [], []);
        var property = Property(owner, "Second");
        var output = Parameter("Second", RefKind.Out);
        var method = Method(owner, MethodKind.Ordinary, Parameter("First", RefKind.Out), output);
        var body = SynthesizedMethodBodyFactory.CreateNominalDeconstructBody(_services, method, [missing, property]);
        CheckOutput(body, output, property);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AutoAccessorsUseTheSameBackingStorageAndReceiverKind(bool isStatic)
    {
        var owner = Make<NamedTypeSymbol>(SymbolKind.Type, "Data", TypeKind.Class);
        var field = new SourceFieldSymbol("storage", _item, isStatic, true, false, null, owner, owner, null, [], []);
        var property = new SourcePropertySymbol("Value", _item, owner, owner, null, [], [], isStatic: isStatic);
        property.SetBackingField(field);
        var value = Parameter("value", RefKind.None);
        var getter = Method(owner, MethodKind.PropertyGet);
        var setter = Method(owner, MethodKind.PropertySet, value);
        var read = SynthesizedMethodBodyFactory.CreateAutoPropertyAccessorBody(_services, getter, property);
        var access = Assert.IsType<BoundFieldAccess>(Assert.IsType<BoundReturnStatement>(Assert.Single(read.Statements)).Expression);
        Assert.Same(field, access.Field);
        Assert.Equal(isStatic, access.Receiver is null);

        var write = SynthesizedMethodBodyFactory.CreateAutoPropertyAccessorBody(_services, setter, property);
        Assert.Collection(write.Statements, statement =>
        {
            var assignment = Assert.IsType<BoundFieldAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);
            Assert.Same(field, assignment.Field);
            Assert.Same(_unit, assignment.UnitType);
            Assert.Equal(isStatic, assignment.Receiver is null);
            var conversion = Assert.IsType<BoundConversionExpression>(assignment.Right);
            Assert.Same(value, Assert.IsType<BoundParameterAccess>(conversion.Expression).Parameter);
        }, statement => Assert.Null(Assert.IsType<BoundReturnStatement>(statement).Expression));
    }

    private void CheckOutput(BoundBlockStatement body, ParameterSymbol output, PropertySymbol property)
    {
        Assert.Collection(body.Statements, statement =>
        {
            var assignment = Assert.IsType<BoundByRefAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);
            Assert.Same(output, Assert.IsType<BoundParameterAccess>(assignment.Reference).Parameter);
            Assert.Same(_item, assignment.ElementType);
            Assert.Same(_unit, assignment.UnitType);
            var conversion = Assert.IsType<BoundConversionExpression>(assignment.Right);
            Assert.True(conversion.Conversion.IsIdentity);
            var call = Assert.IsType<BoundInvocationExpression>(conversion.Expression);
            Assert.Same(property.GetMethod, call.Method);
            Assert.IsType<BoundSelfExpression>(call.Receiver);
        }, statement => Assert.Null(Assert.IsType<BoundReturnStatement>(statement).Expression));
    }

    private SourcePropertySymbol Property(NamedTypeSymbol owner, string name)
    {
        var property = new SourcePropertySymbol(name, _item, owner, owner, null, [], []);
        property.SetAccessors(Method(owner, MethodKind.PropertyGet), null);
        return property;
    }

    private MethodSymbol Method(NamedTypeSymbol owner, MethodKind kind, params ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, kind.ToString());
        Set(method, "get_ContainingType", owner);
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        Set(method, "get_MethodKind", kind);
        Set(method, "get_ReturnType", kind == MethodKind.PropertyGet ? _item : _unit);
        return method;
    }

    private ParameterSymbol Parameter(string name, RefKind kind)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_RefKind", kind);
        Set(parameter, "get_Type", _item);
        return parameter;
    }
}
