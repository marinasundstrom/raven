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
    private readonly UnionDisplayServices _services = Make<UnionDisplayServices>(SymbolKind.Namespace, "Services");

    public SynthesizedBodyUnionStorageTests()
    {
        var types = new Dictionary<SpecialType, NamedTypeSymbol> { [SpecialType.System_Unit] = _unit };
        var nullType = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        Set(nullType, "get_IsReferenceType", false);
        Set(nullType, "get_IsValueType", false);
        Set(nullType, "get_IsNullable", true);
        Set(nullType, "GetMembers", ImmutableArray<Symbol>.Empty);
        Set(nullType, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(_services, "get_NullTypeSymbol", nullType);
        Set(_services, "GetSpecialType", (Func<object?[]?, object?>)(args =>
        {
            var special = (SpecialType)args![0]!;
            if (types.TryGetValue(special, out var type))
                return type;
            type = Named("Runtime", special.ToString());
            Set(type, "get_SpecialType", special);
            Set(type, "get_IsNullable", false);
            Set(type, "get_IsUnionCase", false);
            Set(type, "get_IsReferenceType", special == SpecialType.System_Object);
            Set(type, "get_IsValueType", special != SpecialType.System_Object);
            Set(type, "get_TypeKind", special == SpecialType.System_Object ? TypeKind.Class : TypeKind.Struct);
            Set(type, "get_EnumUnderlyingType", null);
            Set(type, "get_BaseType", null);
            Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
            Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
            Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
            types.Add(special, type);
            return type;
        }));
        Set(_services, "ClassifyConversion", new Conversion(isImplicit: true, isIdentity: true));
    }

    [Theory]
    [InlineData(0, "Choice.Item")]
    [InlineData(1, "Choice.Item(?)")]
    [InlineData(2, "Choice.Item(Left=?, Right=?)")]
    public void DirectAndStoredCasesUseTheSameDisplayAndPayloadOrder(int count, string expected)
    {
        var owner = Union("Choice");
        var item = Case(owner, "Item", 2);
        var obj = _services.GetSpecialType(SpecialType.System_Object);
        var text = _services.GetSpecialType(SpecialType.System_String);
        var concat = DisplayMethod(text, text, true);
        Set(_services, "ResolveStringConcat", concat);
        owner.SetDiscriminatorField(Field(owner, "<Tag>", _services.GetSpecialType(SpecialType.System_Byte)));
        var field = Field(owner, "<ItemPayload>", item);
        owner.SetPayloadFields([field]);
        owner.SetCases([item]);

        var inputs = new List<SourceParameterSymbol>();
        var getters = new List<MethodSymbol>();
        foreach (var name in new[] { "left", "right" }.Take(count))
        {
            inputs.Add(new SourceParameterSymbol(name, obj, item, item, null, [], []));
            var property = new SourcePropertySymbol(UnionFacts.GetCasePropertyName(name), obj, item, item, null, [], []);
            var getter = DisplayMethod(item, obj, false);
            property.SetAccessors(getter, null);
            getters.Add(getter);
        }
        item.SetConstructorParameters(inputs);
        var directHelper = AddFormatter(item);
        var storedHelper = AddFormatter(owner);
        var direct = SynthesizedMethodBodyFactory.CreateUnionCaseToStringBody(_services, Method(item), item);
        Check(Assert.Single(direct.Statements), directHelper);

        var stored = SynthesizedMethodBodyFactory.CreateUnionToStringBody(_services, Method(owner), owner);
        var statements = stored.Statements.ToArray();
        var branch = Assert.IsType<BoundIfStatement>(statements[0]);
        Assert.Equal((byte)3, Assert.IsType<BoundLiteralExpression>(Assert.IsType<BoundBinaryExpression>(branch.Condition).Right).Value);
        Check(branch.ThenNode, storedHelper);
        var fallback = Assert.IsType<BoundReturnStatement>(statements[1]);
        Assert.Equal("<Uninitialized>", Assert.IsType<BoundLiteralExpression>(fallback.Expression).Value);

        MethodSymbol AddFormatter(SourceNamedTypeSymbol type)
        {
            var helper = new SourceMethodSymbol(SynthesizedUnionMethodNames.FormatValueHelper, text, [], type, type, null, [], []);
            helper.SetParameters([new SourceParameterSymbol("value", obj, helper, type, null, [], [])]);
            return helper;
        }

        void Check(BoundStatement statement, MethodSymbol helper)
        {
            var index = 0;
            Assert.Equal(expected, Render(Assert.IsType<BoundReturnStatement>(statement).Expression!));
            Assert.Equal(count, index);

            string Render(BoundExpression expression)
            {
                if (expression is BoundLiteralExpression literal)
                    return Assert.IsType<string>(literal.Value);

                var call = Assert.IsType<BoundInvocationExpression>(expression);
                if (ReferenceEquals(call.Method, concat))
                    return string.Concat(call.Arguments.Select(Render));

                Assert.Same(helper, call.Method);
                var converted = Assert.IsType<BoundConversionExpression>(Assert.Single(call.Arguments));
                var access = Assert.IsType<BoundInvocationExpression>(converted.Expression);
                Assert.Same(getters[index++], access.Method);
                if (ReferenceEquals(helper, directHelper))
                    Assert.IsType<BoundSelfExpression>(access.Receiver);
                else
                    Assert.Same(field, Assert.IsType<BoundFieldAccess>(access.Receiver).Field);
                return "?";
            }
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DeclaredEnumAddsItsNameBeforeTheFormattedPayload(bool useEnum)
    {
        var obj = _services.GetSpecialType(SpecialType.System_Object);
        var text = _services.GetSpecialType(SpecialType.System_String);
        var owner = Named("Example", "Choice");
        Set(owner, "get_IsGenericType", false);
        var helper = DisplayMethod(owner, text, true, Input("value", obj));
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(helper));
        Set(_services, "ResolveStringConcat", DisplayMethod(text, text, true));
        var declared = Named("Example", "Color");
        Set(declared, "get_TypeKind", useEnum ? TypeKind.Enum : TypeKind.Class);
        Set(declared, "get_IsNullable", false);
        var value = new BoundParameterAccess(Input("payload", obj));
        var result = SynthesizedMethodBodyFactory.FormatUnionValue(_services, Method(owner), value, declared);
        var call = Assert.IsType<BoundInvocationExpression>(result);
        if (useEnum)
        {
            var prefix = Assert.IsType<BoundInvocationExpression>(call.Arguments.First());
            Assert.Equal("Color", Assert.IsType<BoundLiteralExpression>(prefix.Arguments.First()).Value);
            Assert.Equal(".", Assert.IsType<BoundLiteralExpression>(prefix.Arguments.Last()).Value);
            call = Assert.IsType<BoundInvocationExpression>(call.Arguments.Last());
        }

        Assert.Same(helper, call.Method);
        Assert.Same(value, Assert.IsType<BoundConversionExpression>(Assert.Single(call.Arguments)).Expression);
    }

    [Theory]
    [InlineData("\"", true)]
    [InlineData("'", true)]
    [InlineData("\"", false)]
    public void QuotedPayloadEscapesBackslashesBeforeTheDelimiterWhenReplaceExists(string quote, bool hasReplace)
    {
        var text = _services.GetSpecialType(SpecialType.System_String);
        var value = new BoundParameterAccess(Input("value", text));
        var replace = DisplayMethod(text, text, false, Input("old", text), Input("new", text));
        var wrong = DisplayMethod(text, text, true, Input("old", text), Input("new", text));
        Set(text, "GetMembers", hasReplace ? ImmutableArray.Create<Symbol>(wrong, replace) : ImmutableArray.Create<Symbol>(wrong));
        Set(_services, "get_StringMemberProvider", text);
        Set(_services, "ResolveStringConcat", DisplayMethod(text, text, true));

        var result = SynthesizedMethodBodyFactory.CreateQuotedStringValue(_services, value, quote);
        var last = Assert.IsType<BoundInvocationExpression>(result);
        var first = Assert.IsType<BoundInvocationExpression>(last.Arguments.First());
        Assert.Equal(quote, Assert.IsType<BoundLiteralExpression>(first.Arguments.First()).Value);
        Assert.Equal(quote, Assert.IsType<BoundLiteralExpression>(last.Arguments.Last()).Value);
        var content = first.Arguments.Last();
        if (!hasReplace)
        {
            Assert.Same(value, content);
            return;
        }

        var delimiter = Assert.IsType<BoundInvocationExpression>(content);
        var slash = Assert.IsType<BoundInvocationExpression>(delimiter.Receiver);
        Assert.Same(replace, delimiter.Method);
        Assert.Same(replace, slash.Method);
        Assert.Same(value, slash.Receiver);
        Assert.Equal(new[] { "\\", "\\\\" }, slash.Arguments.Select(Literal));
        Assert.Equal(new[] { quote, "\\" + quote }, delimiter.Arguments.Select(Literal));

        static string Literal(BoundExpression expression) => Assert.IsType<string>(Assert.IsType<BoundLiteralExpression>(expression).Value);
    }

    [Fact]
    public void ReflectionFreeFormatterHandlesNullStringsCharactersAndOtherObjects()
    {
        var obj = _services.GetSpecialType(SpecialType.System_Object);
        var text = _services.GetSpecialType(SpecialType.System_String);
        var nullableText = new NullableTypeSymbol(text, null, null, null, [], NullableAbiProjection.AnnotatedUnderlyingType);
        var toString = DisplayMethod(obj, nullableText, false);
        Set(obj, "GetMembers", (Func<object?[]?, object?>)(args =>
            args is ["ToString"] ? ImmutableArray.Create<Symbol>(toString) : ImmutableArray<Symbol>.Empty));
        Set(_services, "get_StringMemberProvider", text);
        Set(_services, "ResolveStringConcat", DisplayMethod(text, text, true));
        var helper = Method(obj, Input("value", obj));
        var body = SynthesizedMethodBodyFactory.CreateReflectionFreeUnionFormatValueHelperBody(_services, helper);
        var statements = body.Statements.ToArray();
        Assert.Equal(4, statements.Length);
        Assert.Equal("null", Assert.IsType<BoundLiteralExpression>(Branch(0)).Value);
        Assert.Equal("\"", Delimiter(1));
        Assert.Equal("'", Delimiter(2));
        var fallback = Assert.IsType<BoundReturnStatement>(statements[3]);
        Assert.Same(toString, Assert.IsType<BoundInvocationExpression>(fallback.Expression).Method);

        BoundExpression Branch(int index) => Assert.IsType<BoundReturnStatement>(Assert.IsType<BoundIfStatement>(statements[index]).ThenNode).Expression!;
        object? Delimiter(int index) => Assert.IsType<BoundLiteralExpression>(Assert.IsType<BoundInvocationExpression>(Branch(index)).Arguments.Last()).Value;
    }

    private static MethodSymbol DisplayMethod(NamedTypeSymbol owner, TypeSymbol result, bool isStatic, params ParameterSymbol[] parameters)
    {
        var method = Method(owner, parameters);
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_ReturnType", result);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        return method;
    }

    [Fact]
    public void NullablePayloadRequiresValueToBeNonNullBeforeTryGetSucceeds()
    {
        var owner = Union("Choice");
        var obj = _services.GetSpecialType(SpecialType.System_Object);
        var getter = Method(owner);
        Set(getter, "get_ReturnType", obj);
        Set(getter, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        var property = new SourcePropertySymbol("Value", obj, owner, owner, null, [], []);
        property.SetAccessors(getter, null);
        var payload = Field(owner, "<ObjectPayload>", Annotated(obj));
        owner.SetDiscriminatorField(Field(owner, "<Tag>", _services.GetSpecialType(SpecialType.System_Byte)));
        owner.SetPayloadFields([payload]);
        var output = Input("value", obj, RefKind.Out);

        var hasValue = SynthesizedMethodBodyFactory.CreateUnionHasValuePropertyGetterBody(_services, Method(owner), owner);
        Check(Assert.IsType<BoundReturnStatement>(Assert.Single(hasValue.Statements)).Expression);
        var body = SynthesizedMethodBodyFactory.CreateUnionTryGetValueBody(_services, Method(owner, output), owner, output);
        var tag = Assert.IsType<BoundIfStatement>(body.Statements.ElementAt(1));
        var guard = Assert.IsType<BoundIfStatement>(tag.ThenNode);
        Check(guard.Condition);
        Assert.IsType<BoundBlockStatement>(guard.ThenNode);

        void Check(BoundExpression? expression)
        {
            var comparison = Assert.IsType<BoundBinaryExpression>(expression);
            Assert.Equal(BinaryOperatorKind.Inequality, comparison.Operator.OperatorKind);
            Assert.Same(getter, Assert.IsType<BoundInvocationExpression>(comparison.Left).Method);
            Assert.Null(Assert.IsType<BoundLiteralExpression>(comparison.Right).Value);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ValueUsesTheSelectedTagAndReturnsNullForAnUninitializedCarrier(bool declaredCase)
    {
        var owner = Union("Choice");
        var item = Case(owner, "Item", 2);
        var payload = Field(owner, "<ItemPayload>", item);
        owner.SetDiscriminatorField(Field(owner, "<Tag>", _services.GetSpecialType(SpecialType.System_Byte)));
        owner.SetPayloadFields([payload]);
        if (declaredCase)
            owner.SetCases([item]);
        var method = Method(owner);
        Set(method, "get_ReturnType", _services.GetSpecialType(SpecialType.System_Object));
        var body = SynthesizedMethodBodyFactory.CreateUnionValuePropertyGetterBody(_services, method, owner);
        var statements = body.Statements.ToArray();
        var branch = Assert.IsType<BoundIfStatement>(statements[0]);
        var condition = Assert.IsType<BoundBinaryExpression>(branch.Condition);
        Assert.Equal((byte)(declaredCase ? 3 : 1), Assert.IsType<BoundLiteralExpression>(condition.Right).Value);
        var selected = Assert.IsType<BoundConversionExpression>(Assert.IsType<BoundReturnStatement>(branch.ThenNode).Expression);
        Assert.Same(payload, Assert.IsType<BoundFieldAccess>(selected.Expression).Field);
        Assert.Null(Assert.IsType<BoundLiteralExpression>(Assert.IsType<BoundReturnStatement>(statements[1]).Expression).Value);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TryGetValueUsesTheByRefElementTypeAndInitializesItBeforeAnyBranch(bool available)
    {
        var owner = Union("Choice");
        var content = new SourceNamedTypeSymbol("Content", null, TypeKind.Struct, _root, null, null, [], []);
        var output = Input("value", new RefTypeSymbol(content), RefKind.Out);
        var payload = Field(owner, "<ContentPayload>", available ? content : Union("Other"));
        owner.SetDiscriminatorField(Field(owner, "<Tag>", _services.GetSpecialType(SpecialType.System_Byte)));
        owner.SetPayloadFields([payload]);
        var body = SynthesizedMethodBodyFactory.CreateUnionTryGetValueBody(_services, Method(owner, output), owner, output);
        var statements = body.Statements.ToArray();
        Assert.Equal(available ? 3 : 2, statements.Length);
        var initialize = Write(statements[0]);
        Assert.Same(content, initialize.ElementType);
        Assert.Same(content, Assert.IsType<BoundDefaultValueExpression>(initialize.Right).Type);
        Assert.Same(output, Assert.IsType<BoundParameterAccess>(initialize.Reference).Parameter);
        Assert.Equal(false, Assert.IsType<BoundLiteralExpression>(Assert.IsType<BoundReturnStatement>(statements[^1]).Expression).Value);
        if (available)
        {
            var branch = Assert.IsType<BoundIfStatement>(statements[1]);
            var success = Assert.IsType<BoundBlockStatement>(branch.ThenNode).Statements.ToArray();
            var value = Assert.IsType<BoundConversionExpression>(Write(success[0]).Right);
            Assert.Same(payload, Assert.IsType<BoundFieldAccess>(value.Expression).Field);
            Assert.Equal(true, Assert.IsType<BoundLiteralExpression>(Assert.IsType<BoundReturnStatement>(success[1]).Expression).Value);
        }

        static BoundByRefAssignmentExpression Write(BoundStatement statement)
            => Assert.IsType<BoundByRefAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);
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
