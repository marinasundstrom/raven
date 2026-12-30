using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearReferencesTests
{
    private struct Emitter : LinearReferenceEmitter
    {
        public BoundExpression? Pointer { get; private set; }
        public string? Error { get; private set; }

        public SyntaxNode ReferenceSyntax(BoundExpression expression) => SyntaxFactory.IdentifierName("value");

        public bool PointerValue(BoundExpression expression)
        {
            Pointer = expression;
            return true;
        }

        public bool ArrayAddress(BoundArrayAccessExpression access) => throw new InvalidOperationException();

        public bool FieldReceiver(BoundExpression? receiver, NamedTypeSymbol owner, SyntaxNode syntax) =>
            throw new InvalidOperationException();

        public bool RejectReference(string detail, SyntaxNode syntax)
        {
            Error = detail;
            return false;
        }
    }

    private readonly MethodSymbol source = Make<MethodSymbol>(SymbolKind.Method, "Run");
    private readonly LinearBodyLocals locals = new();

    private LinearReferences References(bool managed, bool pointers = false)
    {
        var target = new EmissionCapabilities([EmissionPrimitiveType.Int32], [LinearInstructionKind.ArgumentAddress],
            allowsManagedReferences: managed, allowsUnmanagedPointers: pointers);
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), target);
        Set(source, "get_IsStatic", true);
        return new(source, new LinearBodyFrame(source, null, false), types, new LinearBodyMembers(source, types),
            locals, new LinearBodyBuilder(target));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndirectPointerUsesPointerCapabilityIndependentlyOfManagedReferences(bool enabled)
    {
        var pointer = new BoundDefaultValueExpression(Make<PointerTypeSymbol>(SymbolKind.Type, "Pointer"));
        var emitter = new Emitter();
        Assert.Equal(enabled, References(!enabled, enabled).Indirect(ref emitter, pointer));
        Assert.Same(enabled ? pointer : null, emitter.Pointer);
        Assert.Equal(enabled ? null : "target does not support unmanaged pointers", emitter.Error);
    }

    [Theory]
    [InlineData(RefKind.None)]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    public void ParameterMustBelongToCurrentFrame(RefKind kind)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", Named("Core", "System.Int32"));
        Set(parameter, "get_RefKind", kind);
        var access = new BoundParameterAccess(parameter);
        var emitter = new Emitter();
        Set(source, "get_Parameters", ImmutableArray.Create(parameter));
        Assert.True(References(true).Lower(ref emitter, access));
        Set(source, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.False(References(true).Lower(ref emitter, access));
        Assert.Contains("captured", emitter.Error);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void InlineOutStorageIsReservedOnceOnlyForOwnedLocals(bool managed, bool owned)
    {
        var integer = Named("Core", "System.Int32");
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(integer, "get_IsNullable", false);
        Set(integer, "get_IsReferenceType", false);
        Set(integer, "get_IsValueType", true);
        var local = Make<LocalSymbol>(SymbolKind.Local, "value");
        Set(local, "get_Type", integer);
        Set(local, "get_ContainingSymbol", owned ? source : Make<MethodSymbol>(SymbolKind.Method, "Outer"));
        var address = new BoundAddressOfExpression(local, integer);
        var references = References(managed);
        var emitter = new Emitter();
        var allowed = managed && owned;
        Assert.Equal(allowed, references.Lower(ref emitter, address));
        Assert.Equal(allowed, references.Lower(ref emitter, address));
        Assert.Equal(allowed, locals.TryGetSlot(local, out _));
        Assert.Equal(allowed ? 1 : 0, locals.Reserve(new(Primitive: EmissionPrimitiveType.Int32)));
    }
}
