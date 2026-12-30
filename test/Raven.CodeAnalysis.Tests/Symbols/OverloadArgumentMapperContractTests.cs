using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class OverloadArgumentMapperContractTests
{
    [Fact]
    public void NamedArgumentsAreReorderedWithCaseInsensitiveLabels()
    {
        var first = Argument("FIRST");
        var second = Argument("second");
        Assert.True(OverloadArgumentMapper.TryMapArguments([Parameter("First"), Parameter("Second")],
            new[] { second, first }, false, out var ordered, out var collector, out var index));
        Assert.Equal(first, ordered[0]);
        Assert.Equal(second, ordered[1]);
        Assert.Empty(collector);
        Assert.Equal(-1, index);
    }

    [Theory]
    [InlineData("unknown")]
    [InlineData("duplicate")]
    [InlineData("late-positional")]
    [InlineData("spread")]
    [InlineData("excess")]
    [InlineData("missing")]
    public void InvalidArgumentPlacementIsRejected(string scenario)
    {
        BoundArgument[] arguments = scenario switch
        {
            "unknown" => [Argument("unknown")],
            "duplicate" => [Argument("first"), Argument("FIRST")],
            "late-positional" => [Argument("second"), Argument()],
            "spread" => [Argument(spread: true), Argument()],
            "excess" => [Argument(), Argument(), Argument()],
            _ => [Argument()]
        };
        Assert.False(OverloadArgumentMapper.TryMapArguments([Parameter("First"), Parameter("Second")], arguments, false, out _));
    }

    [Fact]
    public void OptionalAndEmptySignaturesLeaveUnprovidedSlotsEmpty()
    {
        Assert.True(OverloadArgumentMapper.TryMapArguments([], Array.Empty<BoundArgument>(), false, out var empty));
        Assert.Empty(empty);
        Assert.True(OverloadArgumentMapper.TryMapArguments([Parameter("Optional", optional: true)], Array.Empty<BoundArgument>(), false, out var optional));
        Assert.Null(Assert.Single(optional));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ExtensionReceiverSlotCannotBeProvidedByName(bool explicitReceiver)
    {
        var argument = Argument(explicitReceiver ? "receiver" : null);
        var success = OverloadArgumentMapper.TryMapArguments([Parameter("Receiver"), Parameter("Value")],
            new[] { argument }, true, out var ordered);
        Assert.Equal(!explicitReceiver, success);
        Assert.Null(ordered[0]);
        if (success) Assert.Equal(argument, ordered[1]);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void VariadicArgumentsRetainSourceOrderAndSpreadMarker(bool named)
    {
        var first = Argument();
        var variadic = Argument(named ? "rest" : null, spread: true);
        BoundArgument[] arguments = named ? [first, variadic] : [first, variadic, Argument()];
        Assert.True(OverloadArgumentMapper.TryMapArguments([Parameter("First"), Parameter("Rest", variadic: true)],
            arguments, false, out var ordered, out var collector, out var index));
        Assert.Equal(first, ordered[0]);
        Assert.Null(ordered[1]);
        Assert.Equal(1, index);
        Assert.Equal(arguments.Skip(1), collector);
        Assert.True(collector[0].IsSpread);
    }

    [Fact]
    public void NamedCollectorBeforeFixedArgumentDoesNotConsumeTheFollowingLabel()
    {
        var rest = Argument("rest", spread: true);
        var first = Argument("first");
        Assert.True(OverloadArgumentMapper.TryMapArguments(
            [Parameter("Receiver"), Parameter("First"), Parameter("Rest", variadic: true)],
            new[] { rest, first }, true, out var ordered, out var collector, out var index));
        Assert.Null(ordered[0]);
        Assert.Equal(first, ordered[1]);
        Assert.Null(ordered[2]);
        Assert.Equal(2, index);
        Assert.Equal(rest, Assert.Single(collector));
    }

    [Fact]
    public void ExpandedCollectorOwnsItsArgumentsAndPreservesSpreadOrder()
    {
        var first = Argument("first");
        var spread = Argument(spread: true);
        var last = Argument();
        BoundArgument[] arguments = [first, spread, last];
        Assert.True(OverloadArgumentMapper.TryMapArguments(
            [Parameter("First"), Parameter("Rest", variadic: true)],
            arguments, false, out var ordered, out var collector, out _));
        arguments[1] = first;
        Assert.Equal(first, ordered[0]);
        Assert.Equal(new[] { spread, last }, collector);
    }

    [Fact]
    public void NamedCollectorCannotBeMixedWithMoreCollectorArguments()
    {
        var parameters = ImmutableArray.Create(Parameter("Rest", variadic: true));
        Assert.False(OverloadArgumentMapper.TryMapArguments(parameters, new[] { Argument("rest"), Argument() }, false, out _));
        Assert.False(OverloadArgumentMapper.TryMapArguments(parameters, new[] { Argument(), Argument("rest") }, false, out _));
    }

    [Fact]
    public void PositionalAfterInPositionNamedArgumentUsesTheNextSlot()
    {
        var first = Argument("first");
        var second = Argument();
        Assert.True(OverloadArgumentMapper.TryMapArguments([Parameter("First"), Parameter("Second")], new[] { first, second }, false, out var ordered));
        Assert.Equal(first, ordered[0]);
        Assert.Equal(second, ordered[1]);
    }

    [Fact]
    public void BoundArgumentHasValueEqualityAndPreservesExpressionIdentity()
    {
        var argument = Argument("value", spread: true);
        var equal = new BoundArgument(argument.Expression, argument.RefKind, argument.Name, argument.Syntax, argument.IsSpread);
        Assert.True(argument == equal);
        Assert.Equal(argument.GetHashCode(), equal.GetHashCode());
        Assert.False(argument == Argument("value", spread: true));
        Assert.Same(argument.Expression.Type, argument.Type);
        Assert.Null(argument.Syntax);
    }

    [Fact]
    public void PrimaryConstructorSupportsDeconstructionAndImmutableCopies()
    {
        var argument = Argument("value", spread: true);
        var (expression, refKind, name, syntax, isSpread) = argument;
        Assert.Same(argument.Expression, expression);
        Assert.Equal(RefKind.None, refKind);
        Assert.Equal("value", name);
        Assert.Null(syntax);
        Assert.True(isSpread);
        var copy = argument with { Name = "other", IsSpread = false };
        Assert.Equal("value", argument.Name);
        Assert.True(argument.IsSpread);
        Assert.Equal("other", copy.Name);
        Assert.False(copy.IsSpread);
        Assert.Same(argument.Expression, copy.Expression);
        Assert.NotEqual(argument, copy);
    }

    private static ParameterSymbol Parameter(string name, bool optional = false, bool variadic = false)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, name);
        Set(parameter, "get_HasExplicitDefaultValue", optional);
        Set(parameter, "get_IsVarParams", variadic);
        return parameter;
    }

    private static BoundArgument Argument(string? name = null, bool spread = false)
    {
        var type = Make<TypeSymbol>(SymbolKind.Type, "unit", TypeKind.Struct);
        return new BoundArgument(new BoundUnitExpression(type), RefKind.None, name, IsSpread: spread);
    }
}
