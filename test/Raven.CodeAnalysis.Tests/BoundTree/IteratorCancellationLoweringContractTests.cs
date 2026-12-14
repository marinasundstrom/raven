using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class IteratorCancellationLoweringContractTests
{
    private sealed class Services : BinaryOperatorServices
    {
        public TypeSymbol ErrorTypeSymbol => throw new InvalidOperationException();
        public bool HasRuntimeSelfContract => false;
        public NamedTypeSymbol GetSpecialType(SpecialType type) =>
            type == SpecialType.System_Unit ? Named("Core", "Unit") : throw new InvalidOperationException();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) =>
            throw new InvalidOperationException();
        public TypeSymbol CreateNullableType(TypeSymbol type) => throw new InvalidOperationException();
        public MethodSymbol? ProjectRuntimeSelfOperator(TypeSymbol receiver, MethodSymbol method) =>
            throw new InvalidOperationException();
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNetTokenSelectionResolvesEqualityOnceAndRequiresBothLinkMembers(bool hasFactory, bool hasGetter)
    {
        var token = Named("Core", "CancellationToken");
        Set(token, "get_IsValueType", true);
        var boolean = Named("Core", "Boolean");
        Set(boolean, "get_SpecialType", SpecialType.System_Boolean);
        Set(boolean, "get_IsValueType", true);
        var supplied = Make<ParameterSymbol>(SymbolKind.Parameter, "supplied");
        Set(supplied, "get_Type", token);
        var equals = Make<MethodSymbol>(SymbolKind.Method, "Equals");
        Set(equals, "get_IsStatic", false);
        Set(equals, "get_Parameters", ImmutableArray.Create(supplied));
        Set(equals, "get_ReturnType", boolean);
        Set(token, "GetMembers", ImmutableArray.Create<Symbol>(equals));
        ((IdentityProxy)token).ReadOnce.Add("GetMembers");

        var source = Named("Core", "CancellationTokenSource");
        Set(source, "get_IsValueType", false);
        var factory = Make<MethodSymbol>(SymbolKind.Method, "CreateLinkedTokenSource");
        Set(factory, "get_IsStatic", true);
        Set(factory, "get_Parameters", ImmutableArray.Create(supplied, supplied));
        Set(factory, "get_ReturnType", source);
        Set(factory, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        var getter = Make<MethodSymbol>(SymbolKind.Method, "get_Token");
        Set(getter, "get_ReturnType", token);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Token");
        Set(property, "get_IsStatic", false);
        Set(property, "get_Type", token);
        Set(property, "get_GetMethod", hasGetter ? getter : null);
        Set(source, "GetMembers", object? (object?[]? args) => args![0] switch
        {
            "CreateLinkedTokenSource" when hasFactory => ImmutableArray.Create<Symbol>(factory),
            "CreateLinkedTokenSource" => ImmutableArray<Symbol>.Empty,
            "Token" when hasFactory => ImmutableArray.Create<Symbol>(property),
            _ => throw new InvalidOperationException()
        });

        var original = Field("original", token);
        var effective = Field("effective", token);
        var combined = Field("combined", source);
        var selection = IteratorCancellationLowering.Create(new Services(), original, effective, combined, supplied);
        var suppliedDefault = Assert.IsType<BoundIfStatement>(selection.ElseNode);
        var same = Assert.IsType<BoundIfStatement>(suppliedDefault.ElseNode);
        foreach (var branch in new[] { selection, suppliedDefault, same })
            Assert.Same(equals, Assert.IsType<BoundInvocationExpression>(branch.Condition).Method);
        Assert.Same(supplied, Assert.IsType<BoundParameterAccess>(Value(selection.ThenNode, effective)).Parameter);
        Assert.Same(original, Assert.IsType<BoundFieldAccess>(Value(same.ThenNode, effective)).Field);
        Assert.Same(same.ThenNode, suppliedDefault.ThenNode);
        if (!hasGetter)
        {
            Assert.Same(same.ThenNode, same.ElseNode);
            return;
        }

        var linked = Assert.IsType<BoundBlockStatement>(same.ElseNode);
        Assert.Collection(linked.Statements,
            create => Assert.Same(factory, Assert.IsType<BoundInvocationExpression>(Value(create, combined)).Method),
            read => Assert.Same(getter, Assert.IsType<BoundInvocationExpression>(Value(read, effective)).Method));
    }

    private static BoundExpression Value(BoundStatement statement, FieldSymbol target)
    {
        var assignment = Assert.IsType<BoundFieldAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);
        Assert.Same(target, assignment.Field);
        return assignment.Right;
    }

    private static FieldSymbol Field(string name, TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, name);
        Set(field, "get_Type", type);
        return field;
    }
}
