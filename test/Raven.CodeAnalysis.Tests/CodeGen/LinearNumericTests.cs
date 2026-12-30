using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearNumericTests
{
    [Theory]
    [InlineData(SpecialType.System_Int32, SpecialType.System_Int32, true)]
    [InlineData(SpecialType.System_UInt64, SpecialType.System_Int32, true)]
    [InlineData(SpecialType.System_Int64, SpecialType.System_Int64, false)]
    [InlineData(SpecialType.System_Int32, SpecialType.System_UInt32, false)]
    [InlineData(SpecialType.System_Single, SpecialType.System_Int32, false)]
    public void ShiftRequiresIntegralStorageAndInt32Count(SpecialType left, SpecialType right, bool expected)
    {
        foreach (var kind in new[] { BinaryOperatorKind.ShiftLeft, BinaryOperatorKind.ShiftRight, BinaryOperatorKind.UnsignedShiftRight })
            Assert.Equal(expected, LinearNumeric.TryCreate(left, right, kind, out _));
    }

    [Fact]
    public void OnlyPromotedOperandsAndSupportedBooleanOperationsAreAdmitted()
    {
        const SpecialType boolean = SpecialType.System_Boolean;
        Assert.False(LinearNumeric.TryCreate(SpecialType.System_Int32, SpecialType.System_Int64, BinaryOperatorKind.Addition, out _));
        Assert.False(LinearNumeric.TryCreate(boolean, boolean, BinaryOperatorKind.Addition, out _));
        Assert.False(LinearNumeric.TryCreate(boolean, boolean, BinaryOperatorKind.LogicalAnd, out _));
        Assert.True(LinearNumeric.TryCreate(boolean, boolean, BinaryOperatorKind.BitwiseAnd, out _));
        Assert.True(LinearNumeric.TryCreate(boolean, boolean, BinaryOperatorKind.Inequality, out _));
    }

    [Theory]
    [InlineData(SpecialType.System_Int32, true)]
    [InlineData(SpecialType.System_UInt32, false)]
    [InlineData(SpecialType.System_IntPtr, true)]
    [InlineData(SpecialType.System_UIntPtr, false)]
    public void SignedCheckedArithmeticProfileRejectsUnsignedOverflowRules(SpecialType type, bool expected)
    {
        var capabilities = new EmissionCapabilities([], [
            LinearInstructionKind.CheckedAdd, LinearInstructionKind.CheckedSubtract, LinearInstructionKind.CheckedMultiply]);
        var syntax = SyntaxFactory.IdentifierName("arithmetic");
        foreach (var kind in new[] { BinaryOperatorKind.Addition, BinaryOperatorKind.Subtraction, BinaryOperatorKind.Multiplication })
        {
            var builder = new LinearBodyBuilder(capabilities);
            Assert.True(LinearNumeric.TryCreate(type, type, kind | BinaryOperatorKind.Checked, out var operation));
            operation.Emit(builder, syntax);
            Assert.Equal(expected, builder.TryBuild(new LinearBodyLocals(), out _, out var failure));
            if (!expected)
                Assert.Same(syntax, failure!.Syntax);
        }
    }

    [Theory]
    [InlineData(SpecialType.System_Int32, true)]
    [InlineData(SpecialType.System_Single, false)]
    [InlineData(SpecialType.System_Double, false)]
    public void OrderedOnlyProfileCannotImplementInclusiveFloatingComparisons(SpecialType type, bool expected)
    {
        var capabilities = new EmissionCapabilities([], [
            LinearInstructionKind.Less, LinearInstructionKind.Greater, LinearInstructionKind.Not]);
        foreach (var kind in new[] { BinaryOperatorKind.LessThanOrEqual, BinaryOperatorKind.GreaterThanOrEqual })
        {
            var builder = new LinearBodyBuilder(capabilities);
            Assert.True(LinearNumeric.TryCreate(type, type, kind, out var operation));
            operation.Emit(builder, SyntaxFactory.IdentifierName("comparison"));
            Assert.Equal(expected, builder.TryBuild(new LinearBodyLocals(), out _, out _));
        }
    }

    [Theory]
    [InlineData(SpecialType.System_Int16, true)]
    [InlineData(SpecialType.System_Single, false)]
    [InlineData(SpecialType.System_Double, false)]
    public void CheckedConversionResolvesOnlyIntegralDestinationSymbols(SpecialType target, bool needsSymbol)
    {
        var services = Make<IntrinsicTypeServices>(SymbolKind.Assembly, "Services");
        var requests = new List<SpecialType>();
        Set(services, "GetSpecialType", new Func<object?[]?, object?>(args =>
        {
            requests.Add((SpecialType)args![0]!);
            return Named("Core", "Int16");
        }));
        var builder = new LinearBodyBuilder(null);
        LinearNumeric.EmitConversion(builder, services, SpecialType.System_UInt64, target, SyntaxFactory.IdentifierName("value"), true);

        if (needsSymbol)
            Assert.Equal(target, Assert.Single(requests));
        else
            Assert.Empty(requests);
        Assert.True(builder.TryBuild(new LinearBodyLocals(), out _, out var failure), failure?.Detail);
    }
}
