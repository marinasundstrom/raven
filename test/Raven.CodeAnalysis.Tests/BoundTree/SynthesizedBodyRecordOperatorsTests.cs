using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyRecordOperatorsTests
{
    private readonly RecordOperatorServices _services = Make<RecordOperatorServices>(SymbolKind.Namespace, "Services");
    private readonly NamedTypeSymbol _boolean = Make<NamedTypeSymbol>(SymbolKind.Type, "Boolean", TypeKind.Struct);
    private readonly NamedTypeSymbol _object = Make<NamedTypeSymbol>(SymbolKind.Type, "Object", TypeKind.Class);
    private readonly Symbol _root = Make<Symbol>(SymbolKind.Namespace, "Root");

    public SynthesizedBodyRecordOperatorsTests()
    {
        Set(_boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(_boolean, "get_IsValueType", true);
        Set(_services, "GetSpecialType", (Func<object?[]?, object?>)(args =>
            (SpecialType)args![0]! == SpecialType.System_Object ? _object : _boolean));
        Set(_services, "ClassifyConversion", new Conversion(isImplicit: true, isIdentity: true));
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
        var owner = new SourceNamedTypeSymbol("Data", null, valueType ? TypeKind.Struct : TypeKind.Class,
            _root, null, null, [], []);
        owner.RegisterRecordModifier(true);
        var typed = Method(owner, "Equals", false, Input(owner));
        owner.AddMember(typed);
        var equal = Method(owner, "op_Equality", true, Input(owner), Input(owner));
        var identity = Method(_object, "ReferenceEquals", true, Input(_object), Input(_object));
        Set(_object, "GetMembers", ImmutableArray.Create<Symbol>(identity));
        Set(_services, "get_NullTypeSymbol", Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Class));

        var statements = SynthesizedMethodBodyFactory.CreateRecordEqualityOperatorBody(_services, equal, owner).Statements.ToArray();
        Assert.Equal(valueType ? 1 : 3, statements.Length);
        if (!valueType)
        {
            var first = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundIfStatement>(statements[0]).Condition);
            var second = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundIfStatement>(statements[1]).Condition);
            Assert.Same(identity, first.Method);
            Assert.Same(identity, second.Method);
            Assert.Same(equal.Parameters[1], Assert.IsType<BoundParameterAccess>(first.Arguments.Last()).Parameter);
            Assert.Null(Assert.IsType<BoundLiteralExpression>(second.Arguments.Last()).Value);
        }

        var call = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundReturnStatement>(statements[^1]).Expression);
        Assert.Same(typed, call.Method);
        Assert.Equal(valueType, call.RequiresReceiverAddress);
    }

    private static ParameterSymbol Input(TypeSymbol type)
    {
        var input = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(input, "get_Type", type);
        Set(input, "get_RefKind", RefKind.None);
        return input;
    }

    private MethodSymbol Method(NamedTypeSymbol owner, string name, bool isStatic, params ParameterSymbol[] inputs)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ContainingType", owner);
        Set(method, "get_MethodKind", name.StartsWith("op_", StringComparison.Ordinal) ? MethodKind.UserDefinedOperator : MethodKind.Ordinary);
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(method, "get_Parameters", inputs.ToImmutableArray());
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_ReturnType", _boolean);
        return method;
    }
}
