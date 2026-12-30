using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearPatternBindingsTests
{
    private static NamedTypeSymbol Integer()
    {
        var type = Named("Core", "System.Int32");
        Set(type, "get_IsNullable", false);
        Set(type, "get_SpecialType", SpecialType.System_Int32);
        return type;
    }

    private static LinearPatternBindings Bindings(LinearBodyLocals locals, EmissionCapabilities? target)
        => new(new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target),
            locals, new LinearBodyBuilder(target));

    [Fact]
    public void RebindingTheSameVariableKeepsItsSlot()
    {
        var type = Integer();
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(local, "get_Type", type);
        var locals = new LinearBodyLocals();
        locals.Reserve(new(EmissionPrimitiveType.Boolean));
        var bindings = Bindings(locals, new EmissionCapabilities([EmissionPrimitiveType.Int32], []));
        var syntax = SyntaxFactory.IdentifierName("item");
        Assert.True(bindings.TryBind(new BoundSingleVariableDesignator(local), type, syntax, out var first));
        Assert.True(bindings.TryBind(new BoundSingleVariableDesignator(local), type, syntax, out var second));
        Assert.True(locals.TryGetSlot(local, out var actual));
        Assert.Equal(1, actual);
        Assert.Equal(actual, first);
        Assert.Equal(actual, second);
        Assert.Equal(2, locals.ToImmutable().Length);
    }

    [Fact]
    public void DiscardNeedsNoLocalOrStorageCapability()
    {
        var type = Integer();
        var locals = new LinearBodyLocals();
        var bindings = Bindings(locals, null);
        Assert.True(bindings.TryBind(new BoundDiscardDesignator(type), type, SyntaxFactory.IdentifierName("_"), out _));
        Assert.Empty(locals.ToImmutable());
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnsupportedStorageDoesNotRegisterTheVariable(bool missingTarget)
    {
        var type = Integer();
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(local, "get_Type", type);
        var locals = new LinearBodyLocals();
        var bindings = Bindings(locals, missingTarget ? null : new EmissionCapabilities([], []));
        Assert.False(bindings.TryBind(new BoundSingleVariableDesignator(local), type, SyntaxFactory.IdentifierName("item"), out _));
        Assert.False(locals.TryGetSlot(local, out _));
        Assert.Empty(locals.ToImmutable());
    }
}
