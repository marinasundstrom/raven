using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearBodyFrameTests
{
    private readonly MethodSymbol source = Make<MethodSymbol>(SymbolKind.Method, "Read");
    private readonly NamedTypeSymbol owner = Named("App", "Example.Child");
    private readonly NamedTypeSymbol parent = Named("App", "Example.Parent");
    private readonly LinearBodyBuilder builder = new(null);
    private readonly SyntaxNode syntax = SyntaxFactory.IdentifierName("value");

    public LinearBodyFrameTests()
    {
        Set(source, "get_IsStatic", false);
        Set(source, "get_ContainingType", owner);
        Set(owner, "get_BaseType", parent);
    }

    private LinearBodyFrame WithCaptures(params Symbol[] captures)
    {
        var function = new BoundFunctionExpression([], owner, new BoundSelfExpression(owner), source, owner, captures, []);
        return new(source, function, false);
    }

    [Theory]
    [InlineData(true, 1)]
    [InlineData(false, 2)]
    public void ArgumentIdentitySkipsUnrelatedParameterMetadata(bool isStatic, int expected)
    {
        var first = Make<ParameterSymbol>(SymbolKind.Parameter, "first");
        var second = Make<ParameterSymbol>(SymbolKind.Parameter, "second");
        Set(source, "get_IsStatic", isStatic);
        Set(source, "get_Parameters", ImmutableArray.Create(first, second));
        ((IdentityProxy)(object)source).ReadOnce.Add("get_Parameters");
        Assert.Equal(expected, new LinearBodyFrame(source, null, false).ArgumentIndex(second));
    }

    [Fact]
    public void EquivalentParameterStillFindsItsArgument()
    {
        var original = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        var equivalent = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        foreach (var parameter in new[] { original, equivalent })
        {
            Set(parameter, "get_Type", owner);
            Set(parameter, "get_RefKind", RefKind.None);
            Set(parameter, "get_MacroRole", MacroParameterRole.None);
            Set(parameter, "get_ContainingSymbol", source);
        }
        Set(source, "get_Parameters", ImmutableArray.Create(original));
        Assert.Equal(1, new LinearBodyFrame(source, null, false).ArgumentIndex(equivalent));
    }

    [Fact]
    public void CapturesDoNotRequireLocalSlotsOrFormalArguments()
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        var frame = WithCaptures(local, parameter, owner);
        Assert.True(frame.TryLoadLocal(local, new(), builder, syntax));
        Assert.True(frame.TryLoadParameter(parameter, builder, syntax));
        Assert.True(frame.TryLoadSelf(owner, builder, syntax));
        Assert.True(frame.TryLoadBase(parent, builder, syntax));
    }

    [Fact]
    public void LocalAccessEndsWhenBindingEnds()
    {
        var local = Make<LocalSymbol>(SymbolKind.Local, "item");
        var locals = new LinearBodyLocals();
        var frame = new LinearBodyFrame(source, null, false);
        locals.Bind(local, locals.Reserve(default));
        Assert.True(frame.TryLoadLocal(local, locals, builder, syntax));
        locals.Unbind(local);
        Assert.False(frame.TryLoadLocal(local, locals, builder, syntax));
    }

    [Theory]
    [InlineData(RefKind.None)]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    public void ParameterRequiresAnArgumentOrCapture(RefKind kind)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", owner);
        Set(parameter, "get_RefKind", kind);
        var frame = new LinearBodyFrame(source, null, false);
        Set(source, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.False(frame.TryLoadParameter(parameter, builder, syntax));
        Assert.Null(builder.LastKind);
        Set(source, "get_Parameters", ImmutableArray.Create(parameter));
        Assert.True(frame.TryLoadParameter(parameter, builder, syntax));
    }

    [Fact]
    public void StaticFrameHasNoImplicitReceiver()
    {
        Set(source, "get_IsStatic", true);
        var frame = new LinearBodyFrame(source, null, false);
        Assert.False(frame.TryLoadSelf(owner, builder, syntax));
        Assert.False(frame.TryLoadBase(parent, builder, syntax));
        Assert.Null(builder.LastKind);
    }

    [Fact]
    public void InstanceFrameRequiresMatchingReceiverTypes()
    {
        Set(owner, "get_IsValueType", false);
        var frame = new LinearBodyFrame(source, null, false);
        Assert.False(frame.TryLoadSelf(parent, builder, syntax));
        Assert.False(frame.TryLoadBase(owner, builder, syntax));
        Assert.Null(builder.LastKind);
        Assert.True(frame.TryLoadSelf(owner, builder, syntax));
        Assert.True(frame.TryLoadBase(parent, builder, syntax));
    }
}
