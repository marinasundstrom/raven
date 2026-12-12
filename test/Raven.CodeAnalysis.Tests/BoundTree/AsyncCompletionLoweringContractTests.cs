using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncCompletionLoweringContractTests
{
    private static FieldSymbol MachineField(TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "field");
        Set(field, "get_Type", type);
        return field;
    }

    private static MethodSymbol BuilderMethod(params TypeSymbol[] types)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "SetResult");
        var unit = Named("Core", "Unit");
        Set(unit, "get_IsValueType", true);
        Set(method, "get_ReturnType", unit);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        Set(method, "get_Parameters", types.Select(type =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(parameter, "get_Type", type);
            return parameter;
        }).ToImmutableArray());
        return method;
    }

    [Theory]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void MachineAndBuilderUseTheirOwnReceiverKinds(bool machineIsStruct, bool builderIsStruct)
    {
        var machine = Named("Core", "Machine");
        var builder = Named("Core", "Builder");
        Set(machine, "get_IsValueType", machineIsStruct);
        Set(builder, "get_IsValueType", builderIsStruct);
        var state = MachineField(Named("Core", "Int32"));
        var assignment = AsyncCompletionLowering.AssignState(machine, state, -2, Named("Core", "Unit"));
        var write = Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression);
        Assert.Equal(machineIsStruct, write.RequiresReceiverAddress);
        Assert.Same(state, write.Field);
        Assert.Equal(-2, Assert.IsType<BoundLiteralExpression>(write.Right).Value);

        var field = MachineField(builder);
        var completion = AsyncCompletionLowering.SetResult(machine, field, BuilderMethod(), null);
        var call = Assert.IsType<BoundInvocationExpression>(completion!.Expression);
        Assert.Equal(builderIsStruct, call.RequiresReceiverAddress);
        Assert.Same(field, Assert.IsType<BoundMemberAccessExpression>(call.Receiver).Member);
        Assert.Empty(call.Arguments);
    }

    [Fact]
    public void MissingResultUsesTheDeclaredTypeEvenForStructsAndTypeParameters()
    {
        var machine = Named("Core", "Machine");
        Set(machine, "get_IsValueType", false);
        var builder = MachineField(machine);
        TypeSymbol[] types = [Make<NamedTypeSymbol>(SymbolKind.Type, "Point", TypeKind.Struct), Parameter("T", 0)];
        foreach (var type in types)
        {
            var completion = AsyncCompletionLowering.SetResult(machine, builder, BuilderMethod(type), null);
            var call = Assert.IsType<BoundInvocationExpression>(completion!.Expression);
            Assert.Same(type, Assert.IsType<BoundDefaultValueExpression>(Assert.Single(call.Arguments)).Type);
        }
    }

    [Fact]
    public void VoidCannotSupplyAnArgumentAndUnitRemainsUnit()
    {
        var type = Named("Core", "Void");
        Set(type, "get_SpecialType", SpecialType.System_Void);
        Assert.Null(AsyncCompletionLowering.DefaultValue(type));
        var unit = Named("Core", "Unit");
        Set(unit, "get_SpecialType", SpecialType.System_Unit);
        Assert.Same(unit, Assert.IsType<BoundUnitExpression>(AsyncCompletionLowering.DefaultValue(unit)).Type);
    }

    [Fact]
    public void InvalidBuilderShapesDeclineWithoutDiscardingValues()
    {
        var machine = Named("Core", "Machine");
        var builder = MachineField(machine);
        var value = new BoundSelfExpression(machine);
        Assert.Null(AsyncCompletionLowering.SetResult(machine, builder, null, value));
        Assert.Null(AsyncCompletionLowering.SetResult(machine, builder, BuilderMethod(), value));
        Assert.Null(AsyncCompletionLowering.SetResult(machine, builder, BuilderMethod(machine, machine), value));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyIdentityConversionsPreserveEmptyResults(bool acceptsResult)
    {
        var type = Named("Core", "Object");
        var unit = new BoundUnitExpression(type);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, type);
        Assert.True(AsyncCompletionLowering.IsEmpty(null, acceptsResult));
        Assert.True(AsyncCompletionLowering.IsEmpty(unit, acceptsResult));
        Assert.True(AsyncCompletionLowering.IsEmpty(literal, acceptsResult));
        var boxed = new BoundConversionExpression(unit, type, new Conversion(isBoxing: true));
        Assert.False(AsyncCompletionLowering.IsEmpty(boxed, acceptsResult));
    }

    [Fact]
    public void CompletedTaskIsOnlyEmptyForResultlessBuilders()
    {
        var task = Named("Core", "Task");
        Set(task, "get_SpecialType", SpecialType.System_Threading_Tasks_Task);
        Set(task, "get_IsValueType", false);
        var property = Make<PropertySymbol>(SymbolKind.Property, "CompletedTask");
        Set(property, "get_Type", task);
        Set(property, "get_ContainingType", task);
        var access = new BoundMemberAccessExpression(null, property);
        var identity = new Conversion(isIdentity: true);
        var result = new BoundAsExpression(new BoundConversionExpression(access, task, identity), task, identity);
        Assert.True(AsyncCompletionLowering.IsEmpty(result, acceptsResult: false));
        Assert.False(AsyncCompletionLowering.IsEmpty(result, acceptsResult: true));
        var completion = AsyncCompletionLowering.SetResult(task, MachineField(task), BuilderMethod(task), result);
        Assert.Same(result, Assert.Single(Assert.IsType<BoundInvocationExpression>(completion!.Expression).Arguments));
    }
}
