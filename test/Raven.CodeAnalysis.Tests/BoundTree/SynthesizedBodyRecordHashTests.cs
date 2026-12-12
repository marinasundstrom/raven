using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyRecordHashTests
{
    [Theory]
    [InlineData(true, false)]
    [InlineData(false, false)]
    [InlineData(false, true)]
    public void HashIncludesTheCorrectPrefixAndInstanceFields(bool valueType, bool derived)
    {
        var integer = Type("Int32", SpecialType.System_Int32);
        var runtimeType = Type("Type", SpecialType.System_Type);
        var unit = Type("Unit", SpecialType.System_Unit);
        var hash = Type("HashCode", SpecialType.None);
        var typeParameter = Parameter("T", 0);
        Set(typeParameter, "get_IsNullable", false);
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", typeParameter);
        Set(parameter, "get_RefKind", RefKind.None);
        var add = Method("Add", unit);
        Set(add, "get_TypeParameters", ImmutableArray.Create(typeParameter));
        Set(add, "get_Parameters", ImmutableArray.Create(parameter));
        var constructed = Method("Add", unit);
        var inputs = new List<TypeSymbol>();
        Set(add, "Construct", (Func<object?[]?, object?>)(args =>
        {
            inputs.Add(Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        var finish = Method("ToHashCode", integer);
        var wrong = Method("Static", integer);
        Set(wrong, "get_IsStatic", true);
        Set(hash, "GetMembers", (Func<object?[]?, object?>)(args =>
            ImmutableArray.Create<Symbol>(wrong, (string)args![0]! == "Add" ? add : finish)));

        var services = Make<RecordHashServices>(SymbolKind.Namespace, "Services");
        Set(services, "get_RecordHashCodeType", hash);
        Set(services, "GetSpecialType", (Func<object?[]?, object?>)(args =>
            (SpecialType)args![0]! == SpecialType.System_Int32 ? integer : runtimeType));
        var root = Make<Symbol>(SymbolKind.Namespace, "Root");
        var parent = new SourceNamedTypeSymbol("Parent", null, TypeKind.Class, root, null, null, [], []);
        parent.RegisterRecordModifier(true);
        var baseHash = Method("GetHashCode", integer);
        parent.AddMember(baseHash);
        var owner = new SourceNamedTypeSymbol("Data", derived ? parent : null,
            valueType ? TypeKind.Struct : TypeKind.Class, root, null, null, [], []);
        owner.RegisterRecordModifier(true);
        var contract = new SourcePropertySymbol("EqualityContract", runtimeType, owner, owner, null, [], []);
        var getter = Method("get_EqualityContract", runtimeType);
        contract.SetAccessors(getter, null);
        var field = new SourceFieldSymbol("value", integer, false, false, false, null, owner, owner, null, [], []);
        var method = Method("GetHashCode", integer);
        Set(method, "get_ContainingType", owner);
        Set(method, "get_Locations", ImmutableArray<Location>.Empty);
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);

        var body = SynthesizedMethodBodyFactory.CreateRecordGetHashCodeBody(services, method, owner);
        var statements = body.Statements.ToArray();
        var local = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(statements[0]).Declarators).Local;
        Assert.True(local.IsImplicitlyDeclared);
        Assert.Same(hash, local.Type);
        Assert.Same(method, local.ContainingSymbol);
        Assert.Equal(valueType ? 3 : 4, statements.Length);
        if (!valueType)
        {
            var prefix = Assert.IsType<BoundInvocationExpression>(Addition(statements[1]));
            Assert.Same(derived ? baseHash : getter, prefix.Method);
            Assert.Same(derived ? integer : runtimeType, inputs[0]);
        }

        Assert.Same(field, Assert.IsType<BoundFieldAccess>(Addition(statements[^2])).Field);
        Assert.Same(integer, inputs[^1]);
        var result = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundReturnStatement>(statements[^1]).Expression);
        Assert.Same(finish, result.Method);
        Assert.True(result.RequiresReceiverAddress);
        Assert.Same(local, Assert.IsType<BoundLocalAccess>(result.Receiver).Local);

        BoundExpression Addition(BoundStatement statement)
        {
            var call = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundExpressionStatement>(statement).Expression);
            Assert.Same(constructed, call.Method);
            Assert.True(call.RequiresReceiverAddress);
            Assert.Same(local, Assert.IsType<BoundLocalAccess>(call.Receiver).Local);
            return Assert.Single(call.Arguments);
        }
    }

    private static NamedTypeSymbol Type(string name, SpecialType special)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Struct);
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsValueType", true);
        return type;
    }

    private static MethodSymbol Method(string name, TypeSymbol result)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_ReturnType", result);
        return method;
    }
}
