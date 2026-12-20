using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearTuplePathTests
{
    private static FieldSymbol Field(string name, TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, name);
        Set(field, "get_Type", type);
        return field;
    }

    private static TupleTypeSymbol Tuple(params FieldSymbol[] fields)
    {
        var tuple = Make<TupleTypeSymbol>(SymbolKind.Type, "Tuple", TypeKind.Tuple);
        Set(tuple, "get_TupleElements", fields.ToImmutableArray());
        return tuple;
    }

    [Fact]
    public void PositionUsesMetadataNameAndStopsAtFirstMatch()
    {
        var type = Named("Core", "System.Int32");
        var first = Field("x", type);
        var second = Field("y", type);
        Set(second, "get_MetadataName", "Item2");
        var tuple = Tuple(first, second, Field("Item2", type));
        Assert.Equal(1, LinearTuplePath.IndexOf(tuple, Field("Item2", type)));
        Assert.Equal(-1, LinearTuplePath.IndexOf(tuple, Field("y", type)));
    }

    [Theory]
    [InlineData(0, true, true, true)]
    [InlineData(1, true, true, true)]
    [InlineData(2, true, true, true)]
    [InlineData(2, false, true, true)]
    [InlineData(1, true, false, true)]
    [InlineData(0, true, true, false)]
    public void AssignmentRequiresMutableBoundStorageAndTargetSupport(int depth, bool mutable, bool bound, bool supported)
    {
        var type = Named("Core", "System.Int32");
        Set(type, "get_IsNullable", false);
        Set(type, "get_SpecialType", SpecialType.System_Int32);
        var leaf = Field("Item2", type);
        var inner = Tuple(Field("Item1", type), leaf);
        var next = Field("Item1", inner);
        var middle = Tuple(next, Field("Item2", type));
        var outer = Field("Item2", middle);
        var root = Make<LocalSymbol>(SymbolKind.Local, "root");
        Set(root, "get_IsMutable", mutable);
        Set(root, "get_Type", depth switch { 0 => inner, 1 => middle, _ => Tuple(Field("Item1", type), outer) });
        var locals = new LinearBodyLocals();
        if (bound)
            locals.Bind(root, locals.Reserve(new(Nominal: root.Type as TupleTypeSymbol)));
        BoundExpression receiver = new BoundLocalAccess(root);
        if (depth == 2)
            receiver = new BoundMemberAccessExpression(receiver, outer);
        if (depth > 0)
            receiver = new BoundFieldAccess(receiver, next);
        var assignment = new BoundFieldAssignmentExpression(receiver, leaf, new BoundDefaultValueExpression(type), type);
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(),
            Enum.GetValues<LinearInstructionKind>().Where(kind => supported || kind != LinearInstructionKind.StoreTupleElement));
        var types = new LinearBodyTypes(Make<LoweringContext>(SymbolKind.Assembly, "Context"), capabilities);
        var error = LinearTuplePath.Prepare(assignment, types, locals, out var path);
        if (!mutable || !bound || !supported)
        {
            Assert.Equal("unsupported structural tuple storage", error);
            return;
        }

        Assert.Null(error);
        var builder = new LinearBodyBuilder(capabilities);
        var syntax = SyntaxFactory.IdentifierName("root");
        builder.Emit(LinearInstructionKind.Constant, syntax, 42);
        path.EmitStore(builder, locals, syntax);
        Assert.True(builder.TryBuild(locals, out _, out var failure), failure?.Detail);
    }
}
