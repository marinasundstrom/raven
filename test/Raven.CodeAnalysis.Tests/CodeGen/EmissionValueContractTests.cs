using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class EmissionValueContractTests
{
    [Fact]
    public void EmptyInfoIsTheDefaultAndHasNoStackValue()
    {
        var info = EmitInfo.None;
        Assert.Equal(default(EmitInfo), info);
        Assert.Equal(EmitValueKind.None, info.Kind);
        Assert.False(info.HasValueOnStack);
        Assert.False(info.IsAddress);
        Assert.Null(info.Symbol);
        Assert.Null(info.Local);
        Assert.False(info.WasCaptured);
        Assert.False(info.WasSpilledToLocal);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void AddressInfoPreservesIdentityAndIndependentFlags(bool captured, bool spilled)
    {
        var symbol = MetadataSymbolFixture.Named("Owner", "Example.Value");
        var local = new Local();
        var info = EmitInfo.ForAddress(symbol, local, captured, spilled);
        Assert.Equal(EmitValueKind.Address, info.Kind);
        Assert.True(info.HasValueOnStack);
        Assert.True(info.IsAddress);
        Assert.Same(symbol, info.Symbol);
        Assert.Same(local, info.Local);
        Assert.Equal(captured, info.WasCaptured);
        Assert.Equal(spilled, info.WasSpilledToLocal);
        Assert.Equal(info, EmitInfo.ForAddress(symbol, local, captured, spilled));
        Assert.NotEqual(info, EmitInfo.ForAddress(symbol, new Local(), captured, spilled));
        Assert.NotEqual(info, EmitInfo.ForAddress(MetadataSymbolFixture.Named("Owner", "Example.Value"), local, captured, spilled));
        Assert.Equal(info.GetHashCode(), EmitInfo.ForAddress(symbol, local, captured, spilled).GetHashCode());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ValueInfoPreservesIdentityAndCannotBeSpilled(bool captured)
    {
        var symbol = MetadataSymbolFixture.Named("Owner", "Example.Value");
        var local = new Local();
        var info = EmitInfo.ForValue(symbol, local, captured);
        Assert.Equal(EmitValueKind.Value, info.Kind);
        Assert.True(info.HasValueOnStack);
        Assert.False(info.IsAddress);
        Assert.Same(symbol, info.Symbol);
        Assert.Same(local, info.Local);
        Assert.Equal(captured, info.WasCaptured);
        Assert.False(info.WasSpilledToLocal);
        Assert.NotEqual(info, EmitInfo.ForAddress(symbol, local, captured));
    }

    [Fact]
    public void OptionalInfoPayloadsRemainAbsent()
    {
        Assert.Null(EmitInfo.ForValue().Symbol);
        Assert.Null(EmitInfo.ForValue().Local);
        Assert.Null(EmitInfo.ForAddress().Symbol);
        Assert.Null(EmitInfo.ForAddress().Local);
        Assert.False(EmitInfo.ForValue().WasCaptured);
        Assert.False(EmitInfo.ForAddress().WasSpilledToLocal);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ContextCopyPreservesForceValueAndLeavesOriginalUnchanged(bool forceValue)
    {
        var original = new EmitContext(EmitResultKind.Value, forceValue);
        var changed = original.WithResultKind(EmitResultKind.Address);
        Assert.Equal(EmitResultKind.Address, changed.ResultKind);
        Assert.Equal(forceValue, changed.ForceValue);
        Assert.Equal(EmitResultKind.Value, original.ResultKind);
        Assert.Equal(new EmitContext(EmitResultKind.Address, forceValue), changed);
        Assert.NotEqual(original, changed);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ContextSupportsRecordCopyDeconstructionAndOperators(bool forceValue)
    {
        var original = new EmitContext(EmitResultKind.Value, forceValue);
        var changed = original with { ResultKind = EmitResultKind.Address, ForceValue = !forceValue };
        var (kind, force) = changed;
        Assert.Equal(EmitResultKind.Address, kind);
        Assert.Equal(!forceValue, force);
        Assert.True(changed == new EmitContext(EmitResultKind.Address, !forceValue));
        Assert.True(original != changed);
        Assert.Equal(forceValue, original.ForceValue);
    }

    [Fact]
    public void ContextPresetsMatchTheirNamedContracts()
    {
        Assert.Equal(default(EmitContext), EmitContext.None);
        Assert.Equal(new EmitContext(EmitResultKind.Value, false), EmitContext.Value);
        Assert.Equal(new EmitContext(EmitResultKind.Address, false), EmitContext.Address);
        Assert.Equal(new EmitContext(EmitResultKind.Value, true), EmitContext.RequiredValue);
    }

    [Fact]
    public void ContextPresetsRetainTheirFieldMetadata()
    {
        var type = typeof(EmitContext);
        foreach (var name in new[] { "None", "Value", "Address" })
        {
            var field = type.GetField(name);
            Assert.NotNull(field);
            Assert.True(field.IsStatic);
            Assert.True(field.IsInitOnly);
            Assert.Equal(type, field.FieldType);
        }
        var required = type.GetField("RequiredValue");
        Assert.NotNull(required);
        Assert.True(required.IsStatic);
        Assert.False(required.IsInitOnly);
        Assert.Equal(type, required.FieldType);
    }

    private sealed class Local : IILocal
    {
        public void SetLocalSymInfo(string name) { }
    }
}
