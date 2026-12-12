using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedBodyRecordDisplayTests
{
    private readonly RecordDisplayServices _services = Make<RecordDisplayServices>(SymbolKind.Namespace, "Services");
    private readonly NamedTypeSymbol _builder = Type("StringBuilder", TypeKind.Class);
    private readonly NamedTypeSymbol _boolean = Type("Boolean", TypeKind.Struct);
    private readonly SourceNamedTypeSymbol _owner = new("Pair", null, TypeKind.Struct,
        Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], []);
    private readonly MethodSymbol _append;
    private readonly MethodSymbol _print;
    private int _appendLookups;

    public SynthesizedBodyRecordDisplayTests()
    {
        var obj = Type("Object", TypeKind.Class);
        var text = Type("String", TypeKind.Class);
        var unit = Type("Unit", TypeKind.Struct);
        _owner.RegisterRecordModifier(true);
        _append = Method(_builder, "Append", _builder, Input(obj));
        var wrong = Method(_builder, "Append", _builder, Input(obj, RefKind.Ref));
        var toString = Method(_builder, "ToString", text);
        Set(_builder, "get_Constructors", ImmutableArray.Create(Method(_builder, ".ctor", unit)));
        Set(_builder, "GetMembers", (Func<object?[]?, object?>)(args =>
        {
            if ((string)args![0]! == "ToString")
                return ImmutableArray.Create<Symbol>(toString);
            Assert.Equal("Append", args[0]);
            _appendLookups++;
            return ImmutableArray.Create<Symbol>(wrong, _append);
        }));
        _print = Method(_owner, "PrintMembers", _boolean, Input(_builder));
        Set(_services, "RequireRecordStringBuilder", _builder);
        Set(_services, "get_RecordStackCheck", null);
        Set(_services, "ClassifyConversion", new Conversion(isImplicit: true));
        Set(_services, "GetSpecialType", (Func<object?[]?, object?>)(args => (SpecialType)args![0]! switch
        {
            SpecialType.System_Object => obj,
            SpecialType.System_String => text,
            SpecialType.System_Boolean => _boolean,
            SpecialType.System_Unit => unit,
            _ => throw new InvalidOperationException()
        }));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnrelatedOverloadsDoNotSuppressPrintMembers(bool generic)
    {
        var overload = Method(_owner, "PrintMembers", _boolean, Input(_builder, generic ? RefKind.None : RefKind.Ref));
        Set(overload, "get_IsGenericMethod", generic);
        var syntax = SyntaxTree.ParseText("func PrintMembers() {}").GetRoot();
        Set(overload, "get_DeclaringSyntaxReferences", ImmutableArray.Create(syntax.GetReference()));
        _owner.AddMember(overload);
        Assert.False(SynthesizedMemberSignatures.HasMethod(_owner, "PrintMembers", MethodKind.Ordinary, _builder));
        Assert.Null(SynthesizedMemberSignatures.FindPrintMembers(_owner, _builder));

        _owner.AddMember(_print);
        Assert.True(SynthesizedMemberSignatures.HasMethod(_owner, "PrintMembers", MethodKind.Ordinary, _builder));
        Assert.Same(_print, SynthesizedMemberSignatures.FindPrintMembers(_owner, _builder));
    }

    [Fact]
    public void ToStringSharesAppendAcrossPrefixConditionalSpaceAndSuffix()
    {
        _owner.AddMember(_print);
        var method = Method(_owner, "ToString", _services.GetSpecialType(SpecialType.System_String));
        var statements = SynthesizedMethodBodyFactory.CreateRecordToStringBody(_services, method, _owner).Statements.ToArray();
        Assert.Equal(1, _appendLookups);
        Assert.Equal("Pair { ", Text(statements[1]));
        var guard = Assert.IsType<BoundIfStatement>(statements[2]);
        Assert.Same(_print, Assert.IsType<BoundInvocationExpression>(guard.Condition).Method);
        Assert.Equal(" ", Text(guard.ThenNode));
        Assert.Equal("}", Text(statements[3]));
        var result = Assert.IsType<BoundReturnStatement>(statements[4]);
        Assert.Equal("ToString", Assert.IsType<BoundInvocationExpression>(result.Expression).Method.Name);
    }

    [Fact]
    public void PrintMembersFiltersFieldsAndReusesAppendAcrossMembers()
    {
        var first = Field("First", Accessibility.Public);
        Field("Hidden", Accessibility.Private);
        Field("Shared", Accessibility.Public, isStatic: true);
        var last = Field("Last", Accessibility.Public);
        var statements = SynthesizedMethodBodyFactory.CreateRecordPrintMembersBody(_services, _print, _owner).Statements.ToArray();
        Assert.Equal(1, _appendLookups);
        Assert.Equal(10, statements.Length);
        Assert.Equal(", ", Text(Assert.IsType<BoundIfStatement>(statements[1]).ThenNode));
        Assert.Equal("First = ", Text(statements[2]));
        Assert.Same(first, Assert.IsType<BoundFieldAccess>(Value(statements[3])).Field);
        Assert.Equal("Last = ", Text(statements[6]));
        Assert.Same(last, Assert.IsType<BoundFieldAccess>(Value(statements[7])).Field);
    }

    [Fact]
    public void EmptyPrintMembersKeepsTheStackCheckWithoutResolvingAppend()
    {
        var check = Method(_builder, "EnsureSufficientExecutionStack", _services.GetSpecialType(SpecialType.System_Unit));
        Set(check, "get_IsStatic", true);
        Set(_services, "get_RecordStackCheck", check);
        var statements = SynthesizedMethodBodyFactory.CreateRecordPrintMembersBody(_services, _print, _owner).Statements.ToArray();
        Assert.Equal(0, _appendLookups);
        var expression = Assert.IsType<BoundExpressionStatement>(statements[0]);
        Assert.Same(check, Assert.IsType<BoundInvocationExpression>(expression.Expression).Method);
        var flag = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(statements[1]).Declarators);
        Assert.Equal(false, Assert.IsType<BoundLiteralExpression>(flag.Initializer).Value);
        Assert.Same(flag.Local, Assert.IsType<BoundLocalAccess>(Assert.IsType<BoundReturnStatement>(statements[2]).Expression).Local);
    }

    private SourceFieldSymbol Field(string name, Accessibility accessibility, bool isStatic = false)
        => new(name, _boolean, isStatic, false, false, null, _owner, _owner, null, [], [], declaredAccessibility: accessibility);

    private string Text(BoundStatement statement)
        => Assert.IsType<string>(Assert.IsType<BoundLiteralExpression>(Value(statement)).Value);

    private BoundExpression Value(BoundStatement statement)
    {
        var call = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundExpressionStatement>(statement).Expression);
        Assert.Same(_append, call.Method);
        return Assert.IsType<BoundConversionExpression>(Assert.Single(call.Arguments)).Expression;
    }

    private static NamedTypeSymbol Type(string name, TypeKind kind)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, kind);
        Set(type, "get_IsValueType", kind == TypeKind.Struct);
        Set(type, "get_IsReferenceType", kind == TypeKind.Class);
        return type;
    }

    private static ParameterSymbol Input(TypeSymbol type, RefKind kind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", kind);
        return parameter;
    }

    private static MethodSymbol Method(NamedTypeSymbol owner, string name, TypeSymbol result, params ParameterSymbol[] inputs)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ContainingType", owner);
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_Parameters", inputs.ToImmutableArray());
        Set(method, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(method, "get_Locations", ImmutableArray<Location>.Empty);
        Set(method, "get_IsStatic", false);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_ReturnType", result);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        return method;
    }
}
