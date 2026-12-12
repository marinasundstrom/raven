using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyRecordOperatorsTests
{
    private readonly RecordEqualityServices _services = Make<RecordEqualityServices>(SymbolKind.Namespace, "Services");
    private readonly NamedTypeSymbol _boolean = Make<NamedTypeSymbol>(SymbolKind.Type, "Boolean", TypeKind.Struct);
    private readonly NamedTypeSymbol _object = Make<NamedTypeSymbol>(SymbolKind.Type, "Object", TypeKind.Class);
    private readonly MethodSymbol _identity;
    private readonly Symbol _root = Make<Symbol>(SymbolKind.Namespace, "Root");

    public SynthesizedBodyRecordOperatorsTests()
    {
        Set(_boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(_boolean, "get_IsValueType", true);
        Set(_boolean, "get_EnumUnderlyingType", null);
        Set(_boolean, "get_IsNullable", false);
        Set(_boolean, "get_IsReferenceType", false);
        Set(_services, "GetSpecialType", (Func<object?[]?, object?>)(args =>
            (SpecialType)args![0]! == SpecialType.System_Object ? _object : _boolean));
        Set(_services, "ClassifyConversion", new Conversion(isImplicit: true, isIdentity: true));
        _identity = Method(_object, "ReferenceEquals", true, Input(_object), Input(_object));
        Set(_object, "GetMembers", ImmutableArray.Create<Symbol>(_identity));
        Set(_services, "get_NullTypeSymbol", Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Class));
    }

    [Fact]
    public void InequalityNegatesOnlyTheMatchingEqualityOverload()
    {
        var owner = new SourceNamedTypeSymbol("Data", null, TypeKind.Struct, _root, null, null, [], []);
        var other = new SourceNamedTypeSymbol("Other", null, TypeKind.Struct, _root, null, null, [], []);
        var left = Input(owner);
        var right = Input(owner);
        owner.AddMember(Method(owner, "op_Equality", true, left, Input(other)));
        var equal = Method(owner, "op_Equality", true, left, right);
        owner.AddMember(equal);
        var unequal = Method(owner, "op_Inequality", true, left, right);

        var body = SynthesizedMethodBodyFactory.CreateRecordInequalityOperatorBody(_services, unequal);
        var result = Assert.IsType<BoundReturnStatement>(Assert.Single(body.Statements));
        var negation = Assert.IsType<BoundUnaryExpression>(result.Expression);
        var call = Assert.IsType<BoundInvocationExpression>(negation.Operand);
        Assert.Same(equal, call.Method);
        Assert.Same(left, Assert.IsType<BoundParameterAccess>(call.Arguments.First()).Parameter);
        Assert.Same(right, Assert.IsType<BoundParameterAccess>(call.Arguments.Last()).Parameter);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyClassEqualityGuardsIdentityAndNullBeforeTypedEquals(bool valueType)
    {
        var owner = Record(valueType);
        var typed = Method(owner, "Equals", false, Input(owner));
        owner.AddMember(typed);
        var equal = Method(owner, "op_Equality", true, Input(owner), Input(owner));
        var statements = SynthesizedMethodBodyFactory.CreateRecordEqualityOperatorBody(_services, equal, owner).Statements.ToArray();
        Assert.Equal(valueType ? 1 : 3, statements.Length);
        if (!valueType)
        {
            var first = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundIfStatement>(statements[0]).Condition);
            var second = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundIfStatement>(statements[1]).Condition);
            Assert.Same(_identity, first.Method);
            Assert.Same(_identity, second.Method);
            Assert.Same(equal.Parameters[1], Assert.IsType<BoundParameterAccess>(first.Arguments.Last()).Parameter);
            Assert.Null(Assert.IsType<BoundLiteralExpression>(second.Arguments.Last()).Value);
        }

        var call = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundReturnStatement>(statements[^1]).Expression);
        Assert.Same(typed, call.Method);
        Assert.Equal(valueType, call.RequiresReceiverAddress);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ObjectEqualsUsesTheTypedOverloadAfterTestingOrCasting(bool valueType)
    {
        var owner = Record(valueType);
        var typed = Method(owner, "Equals", false, Input(owner));
        owner.AddMember(typed);
        var method = Method(owner, "Equals", false, Input(_object));
        var statements = SynthesizedMethodBodyFactory.CreateRecordObjectEqualsBody(_services, method, owner).Statements.ToArray();
        Assert.Equal(2, statements.Length);
        BoundReturnStatement result;
        if (valueType)
        {
            var guard = Assert.IsType<BoundIfStatement>(statements[0]);
            Assert.IsType<BoundIsPatternExpression>(guard.Condition);
            result = Assert.IsType<BoundReturnStatement>(guard.ThenNode);
            Assert.Equal(false, Assert.IsType<BoundLiteralExpression>(Assert.IsType<BoundReturnStatement>(statements[1]).Expression).Value);
        }
        else
        {
            var local = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(statements[0]).Declarators);
            Assert.IsType<BoundAsExpression>(local.Initializer);
            Assert.Same(owner, local.Local.Type);
            result = Assert.IsType<BoundReturnStatement>(statements[1]);
        }

        var call = Assert.IsType<BoundInvocationExpression>(result.Expression);
        Assert.Same(typed, call.Method);
        Assert.Equal(valueType, call.RequiresReceiverAddress);
    }

    [Fact]
    public void VirtualEqualsSelectsTheObjectOverload()
    {
        var owner = Record(false);
        var wrong = Method(_object, "Equals", false, Input(_object, RefKind.Ref));
        var target = Method(_object, "Equals", false, Input(_object));
        Set(_object, "GetMembers", ImmutableArray.Create<Symbol>(wrong, target));
        var call = Assert.IsType<BoundInvocationExpression>(
            SynthesizedMethodBodyFactory.CreateRecordVirtualEqualsInvocation(_services,
                new BoundSelfExpression(owner), new BoundParameterAccess(Input(owner))));
        Assert.Same(target, call.Method);
        Assert.IsType<BoundConversionExpression>(call.Receiver);
        Assert.IsType<BoundConversionExpression>(Assert.Single(call.Arguments));
    }

    [Fact]
    public void EmptyStructEqualityNeedsNoComparer()
    {
        var owner = Record(true);
        var method = Method(owner, "Equals", false, Input(owner));
        var body = SynthesizedMethodBodyFactory.CreateRecordTypedEqualsBody(_services, method, owner);
        var result = Assert.IsType<BoundReturnStatement>(Assert.Single(body.Statements));
        Assert.Equal(true, Assert.IsType<BoundLiteralExpression>(result.Expression).Value);
    }

    [Fact]
    public void DerivedEqualityGuardsNullAndCallsTypedBaseEquals()
    {
        var parent = Record(false);
        var typed = Method(parent, "Equals", false, Input(parent));
        parent.AddMember(typed);
        var owner = new SourceNamedTypeSymbol("Child", parent, TypeKind.Class, _root, null, null, [], []);
        owner.RegisterRecordModifier(true);
        var method = Method(owner, "Equals", false, Input(owner));
        var statements = SynthesizedMethodBodyFactory.CreateRecordTypedEqualsBody(_services, method, owner).Statements.ToArray();
        Assert.Equal(2, statements.Length);
        var guard = Assert.IsType<BoundIfStatement>(statements[0]);
        Assert.Equal(false, Assert.IsType<BoundLiteralExpression>(Assert.IsType<BoundReturnStatement>(guard.ThenNode).Expression).Value);
        var call = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundReturnStatement>(statements[1]).Expression);
        Assert.Same(typed, call.Method);
        Assert.IsType<BoundBaseExpression>(call.Receiver);
    }

    [Fact]
    public void FieldEqualityResolvesOneComparerDefinitionAndPreservesOrder()
    {
        var owner = Record(true);
        var first = new SourceFieldSymbol("first", _boolean, false, false, false, null, owner, owner, null, [], []);
        var second = new SourceFieldSymbol("second", _boolean, false, false, false, null, owner, owner, null, [], []);
        var comparer = Make<NamedTypeSymbol>(SymbolKind.Type, "Comparer", TypeKind.Class);
        var getter = Method(comparer, "get_Default", true);
        Set(getter, "get_ReturnType", comparer);
        Set(comparer, "get_IsValueType", false);
        Set(comparer, "get_IsReferenceType", true);
        Set(getter, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Default");
        Set(property, "get_GetMethod", getter);
        var equals = Method(comparer, "Equals", false, Input(_boolean), Input(_boolean));
        Set(comparer, "GetMembers", ImmutableArray.Create<Symbol>(property, equals));
        var definition = Make<NamedTypeSymbol>(SymbolKind.Type, "Comparer", TypeKind.Class);
        Set(definition, "Construct", comparer);
        var lookups = 0;
        Set(_services, "RequireEqualityComparerDefinition", (Func<object?[]?, object?>)(_ =>
        {
            lookups++;
            return definition;
        }));

        var method = Method(owner, "Equals", false, Input(owner));
        var body = SynthesizedMethodBodyFactory.CreateRecordTypedEqualsBody(_services, method, owner);
        var result = Assert.IsType<BoundReturnStatement>(Assert.Single(body.Statements));
        var comparison = Assert.IsType<BoundBinaryExpression>(result.Expression);
        Assert.Equal(BinaryOperatorKind.LogicalAnd, comparison.Operator.OperatorKind);
        Assert.Equal(1, lookups);
        CheckField(comparison.Left, first);
        CheckField(comparison.Right, second);

        void CheckField(BoundExpression expression, FieldSymbol field)
        {
            var call = Assert.IsType<BoundInvocationExpression>(expression);
            Assert.Same(equals, call.Method);
            Assert.Same(getter, Assert.IsType<BoundInvocationExpression>(call.Receiver).Method);
            Assert.Equal(2, call.Arguments.Count());
            Assert.All(call.Arguments, argument => Assert.Same(field, Assert.IsType<BoundFieldAccess>(argument).Field));
        }
    }

    private SourceNamedTypeSymbol Record(bool valueType)
    {
        var owner = new SourceNamedTypeSymbol("Data", null, valueType ? TypeKind.Struct : TypeKind.Class,
            _root, null, null, [], []);
        owner.RegisterRecordModifier(true);
        return owner;
    }

    private static ParameterSymbol Input(TypeSymbol type, RefKind refKind = RefKind.None)
    {
        var input = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(input, "get_Type", type);
        Set(input, "get_RefKind", refKind);
        return input;
    }

    private MethodSymbol Method(NamedTypeSymbol owner, string name, bool isStatic, params ParameterSymbol[] inputs)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ContainingType", owner);
        Set(method, "get_MethodKind", name.StartsWith("op_", StringComparison.Ordinal) ? MethodKind.UserDefinedOperator : MethodKind.Ordinary);
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(method, "get_Locations", ImmutableArray<Location>.Empty);
        Set(method, "get_Parameters", inputs.ToImmutableArray());
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_ReturnType", _boolean);
        return method;
    }
}
