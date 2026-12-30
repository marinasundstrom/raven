using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Ops = Raven.CodeAnalysis.Operations;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class OperationClassificationContractTests
{
    [Theory]
    [InlineData((int)BinaryOperatorKind.None, Ops.BinaryOperatorKind.None)]
    [InlineData((int)BinaryOperatorKind.Addition, Ops.BinaryOperatorKind.Add)]
    [InlineData((int)BinaryOperatorKind.Subtraction, Ops.BinaryOperatorKind.Subtract)]
    [InlineData((int)BinaryOperatorKind.Multiplication, Ops.BinaryOperatorKind.Multiply)]
    [InlineData((int)BinaryOperatorKind.Division, Ops.BinaryOperatorKind.Divide)]
    [InlineData((int)BinaryOperatorKind.Equality, Ops.BinaryOperatorKind.Equals)]
    [InlineData((int)BinaryOperatorKind.Inequality, Ops.BinaryOperatorKind.NotEquals)]
    [InlineData((int)BinaryOperatorKind.GreaterThan, Ops.BinaryOperatorKind.GreaterThan)]
    [InlineData((int)BinaryOperatorKind.LessThan, Ops.BinaryOperatorKind.LessThan)]
    [InlineData((int)BinaryOperatorKind.GreaterThanOrEqual, Ops.BinaryOperatorKind.GreaterThanOrEqual)]
    [InlineData((int)BinaryOperatorKind.LessThanOrEqual, Ops.BinaryOperatorKind.LessThanOrEqual)]
    [InlineData((int)BinaryOperatorKind.Modulo, Ops.BinaryOperatorKind.Remainder)]
    [InlineData((int)BinaryOperatorKind.BitwiseAnd, Ops.BinaryOperatorKind.And)]
    [InlineData((int)BinaryOperatorKind.BitwiseOr, Ops.BinaryOperatorKind.Or)]
    [InlineData((int)BinaryOperatorKind.BitwiseXor, Ops.BinaryOperatorKind.ExclusiveOr)]
    [InlineData((int)BinaryOperatorKind.LogicalAnd, Ops.BinaryOperatorKind.ConditionalAnd)]
    [InlineData((int)BinaryOperatorKind.LogicalOr, Ops.BinaryOperatorKind.ConditionalOr)]
    [InlineData((int)BinaryOperatorKind.StringConcatenation, Ops.BinaryOperatorKind.Concatenate)]
    [InlineData((int)BinaryOperatorKind.ShiftLeft, Ops.BinaryOperatorKind.LeftShift)]
    [InlineData((int)BinaryOperatorKind.ShiftRight, Ops.BinaryOperatorKind.RightShift)]
    [InlineData((int)BinaryOperatorKind.UnsignedShiftRight, Ops.BinaryOperatorKind.UnsignedRightShift)]
    [InlineData(127, Ops.BinaryOperatorKind.None)]
    public void BinaryMeaningIsIndependentOfCheckedAndLiftedFlags(int value, Ops.BinaryOperatorKind expected)
    {
        var kind = (BinaryOperatorKind)value;
        Assert.Equal(expected, Ops.OperationClassification.Binary(kind));
        Assert.Equal(expected, Ops.OperationClassification.Binary(kind | BinaryOperatorKind.Checked));
        Assert.Equal(expected, Ops.OperationClassification.Binary(kind | BinaryOperatorKind.Lifted));
        Assert.Equal(expected, Ops.OperationClassification.Binary(kind | BinaryOperatorKind.Checked | BinaryOperatorKind.Lifted));
    }

    [Fact]
    public void MemberReferencesUseTheKindOfTheResolvedSymbol()
    {
        Assert.Equal(Ops.OperationKind.FieldReference, Ops.OperationClassification.Member(Make<FieldSymbol>(SymbolKind.Field, "F")));
        Assert.Equal(Ops.OperationKind.PropertyReference, Ops.OperationClassification.Member(Make<PropertySymbol>(SymbolKind.Property, "P")));
        Assert.Equal(Ops.OperationKind.MethodReference, Ops.OperationClassification.Member(Make<MethodSymbol>(SymbolKind.Method, "M")));
        Assert.Equal(Ops.OperationKind.None, Ops.OperationClassification.Member(Make<EventSymbol>(SymbolKind.Event, "E")));
    }

    [Fact]
    public void RequiredAndNullableLayersPreserveTheUnderlyingOperation()
    {
        var type = Named("Core", "Item");
        var value = new BoundDefaultValueExpression(type);
        BoundExpression wrapped = value;
        for (var index = 0; index < 512; index++)
            wrapped = new BoundRequiredResultExpression(new BoundNullableValueExpression(wrapped, type));

        Assert.Same(value, Ops.OperationClassification.Unwrap(wrapped, SyntaxFactory.IdentifierName("value")));
    }

    [Fact]
    public void ComprehensionUnwrapsOnlyAtItsOwnElementSyntax()
    {
        var tree = SyntaxTree.ParseText("let xs = [for n in numbers => n]");
        var syntax = tree.GetRoot().DescendantNodes().OfType<CollectionComprehensionElementSyntax>().Single();
        var type = Named("Core", "Item");
        var value = new BoundDefaultValueExpression(type);
        var comprehension = new BoundCollectionComprehensionExpression(type, value,
            Make<LocalSymbol>(SymbolKind.Local, "n"), null, value, type);
        var spread = new BoundSpreadElement(comprehension);
        var ordinary = new BoundSpreadElement(value);
        Assert.Same(comprehension, Ops.OperationClassification.Unwrap(spread, syntax));
        Assert.Same(spread, Ops.OperationClassification.Unwrap(spread, syntax.Target));
        Assert.Same(ordinary, Ops.OperationClassification.Unwrap(ordinary, syntax));
    }
}
