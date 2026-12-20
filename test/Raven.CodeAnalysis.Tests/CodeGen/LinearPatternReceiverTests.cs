using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearPatternReceiverTests
{
    private static NamedTypeSymbol Primitive(SpecialType special)
    {
        var type = Named("Core", special.ToString());
        Set(type, "get_SpecialType", special);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsReferenceType", special == SpecialType.System_String);
        Set(type, "get_IsValueType", special == SpecialType.System_Int32);
        return type;
    }

    private static LinearPatternReceiver Receiver(LinearBodyLocals locals, params LinearInstructionKind[] operations)
    {
        var target = new EmissionCapabilities([EmissionPrimitiveType.String, EmissionPrimitiveType.Int32], operations);
        return new(new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target),
            locals, new LinearBodyBuilder(target));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TestingDoesNotRequireTheConversionNeededForCapture(bool reference)
    {
        var input = Primitive(SpecialType.System_String);
        var declared = reference ? input : Primitive(SpecialType.System_Int32);
        var syntax = SyntaxFactory.IdentifierName("item");
        var locals = new LinearBodyLocals();
        var testOnly = Receiver(locals, LinearInstructionKind.TypeTest);
        Assert.True(testOnly.CanTest(input, declared));
        Assert.False(testOnly.TryCapture(input, declared, syntax, 0));
        Assert.False(testOnly.TryProperty(input, declared, syntax, 0, out _));
        Assert.Equal("unsupported deconstruction receiver conversion",
            testOnly.Deconstruction(input, declared, null, syntax, 0));
        Assert.Empty(locals.ToImmutable());

        var enabled = Receiver(locals, LinearInstructionKind.TypeTest,
            reference ? LinearInstructionKind.ReferenceConvert : LinearInstructionKind.UnboxAny);
        Assert.True(enabled.TryCapture(input, declared, syntax, 0));
        Assert.Equal(reference, enabled.TryProperty(input, declared, syntax, 0, out _));
        Assert.Null(enabled.Deconstruction(input, declared, null, syntax, 0));
    }

    [Fact]
    public void ExactValueDeconstructionNeedsNoRuntimeTypeTest()
    {
        var input = Primitive(SpecialType.System_Int32);
        var locals = new LinearBodyLocals();
        var receiver = Receiver(locals);
        var syntax = SyntaxFactory.IdentifierName("item");
        Assert.False(receiver.CanTest(input, input));
        Assert.Null(receiver.Deconstruction(input, input, input, syntax, 0));
        Assert.Equal("unsupported deconstruction pattern receiver",
            receiver.Deconstruction(input, input, Primitive(SpecialType.System_String), syntax, 0));
        Assert.Empty(locals.ToImmutable());
    }
}
