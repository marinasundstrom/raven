using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ElementAccessBindingTests
{
    [Theory]
    [InlineData(1, "i", true)]
    [InlineData(1, "i, j", false)]
    [InlineData(2, "i", false)]
    [InlineData(2, "i, j", true)]
    [InlineData(1, "index", true)]
    [InlineData(2, "index, j", false)]
    [InlineData(2, "i, index", false)]
    public void ReadAndWriteRequireOneIndexPerDimension(int rank, string indices, bool valid)
    {
        var host = new Services();
        var type = ArrayType(host.Item, rank);
        var syntax = Parse(indices);
        var receiver = new BoundTypeExpression(type);
        var diagnostics = new DiagnosticBag();
        var read = ElementAccessBinding.Read(host, diagnostics, receiver, syntax.ArgumentList, syntax);
        var writeDiagnostics = new DiagnosticBag();
        var write = ElementAccessBinding.Validate(writeDiagnostics, type, host.Values.ToArray(), syntax, write: true);

        Assert.Equal(indices.Split(", "), host.Names);
        if (valid)
        {
            Assert.Same(host.Item, Assert.IsType<BoundArrayAccessExpression>(read).Type);
            Assert.Null(write);
            Assert.True(diagnostics.IsEmpty);
            Assert.True(writeDiagnostics.IsEmpty);
        }
        else
        {
            Assert.IsType<BoundErrorExpression>(read);
            Assert.NotNull(write);
            Assert.Equal("RAV0021", Assert.Single(diagnostics.AsEnumerable()).Id);
            Assert.Equal("RAV0021", Assert.Single(writeDiagnostics.AsEnumerable()).Id);
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AllIndicesBindButFirstErrorWins(bool failedReceiver)
    {
        var host = new Services { FailIndices = true };
        var syntax = Parse("i, j");
        BoundExpression receiver = failedReceiver ? new BoundErrorExpression(host.Item) : new BoundTypeExpression(host.Item);
        var result = ElementAccessBinding.Read(host, new DiagnosticBag(), receiver, syntax.ArgumentList, syntax);
        Assert.Equal(new[] { "i", "j" }, host.Names);
        Assert.Same(failedReceiver ? receiver : host.Values[0], result);
    }

    [Fact]
    public void ArraySliceUsesSelectedRuntimeResultAndCannotBeAssigned()
    {
        var host = new Services();
        var type = ArrayType(host.Item, 1);
        var syntax = Parse("range");
        var receiver = new BoundTypeExpression(type);
        var result = ElementAccessBinding.Read(host, new DiagnosticBag(), receiver, syntax.ArgumentList, syntax);
        Assert.Same(host.SliceResult, result.Type);
        Assert.Same(host.SliceMethod, Assert.IsType<BoundInvocationExpression>(result).Method);
        var diagnostics = new DiagnosticBag();
        Assert.NotNull(ElementAccessBinding.Validate(diagnostics, type, host.Values.ToArray(), syntax, write: true));
        Assert.Equal("RAV0131", Assert.Single(diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void StringRangeUsesDeclaredIndexerWhenTargetSuppliesNoSliceHelper()
    {
        var host = new StringIndexerServices();
        var compilation = Compilation.Create("StringIndexer", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var text = compilation.GetSpecialType(SpecialType.System_String);
        var receiver = new BoundTypeExpression(text);
        var syntax = Parse("range");
        var diagnostics = new DiagnosticBag();

        var result = ElementAccessBinding.Read(host, diagnostics, receiver, syntax.ArgumentList, syntax);

        Assert.Same(receiver, result);
        Assert.True(diagnostics.IsEmpty);
        Assert.Equal("range", Assert.Single(host.Names));
    }

    private sealed class StringIndexerServices : Services
    {
        public override RuntimeRangeSliceMembers? RuntimeSlice(TypeSymbol receiver, TypeSymbol range) => null;

        public override BoundExpression ReadIndexer(BoundExpression receiver, BoundExpression[] arguments,
            SeparatedSyntaxList<ArgumentSyntax> syntax, SyntaxNode node)
        {
            Assert.Same(Assert.Single(Values), Assert.Single(arguments));
            return receiver;
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RuntimeRangeUsesReceiverAndBoundsOnce(bool valueType)
    {
        var host = new Services();
        var owner = Named("A", "Buffer");
        Set(owner, "get_IsValueType", valueType);
        var syntax = Parse("range");
        var result = ElementAccessBinding.Read(host, new DiagnosticBag(), new BoundTypeExpression(owner), syntax.ArgumentList, syntax);
        Assert.Same(host.SliceResult, result.Type);
        Assert.Equal(new TypeSymbol[] { owner, host.RangeType, host.Offsets }, host.Temporaries);
        Assert.Equal("range", Assert.Single(host.Names));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RefIndexerUsesProjectedGetterElementWhenAvailable(bool wrapped)
    {
        var indexer = Make<PropertySymbol>(SymbolKind.Property, "Item");
        var getter = Make<MethodSymbol>(SymbolKind.Method, "get_Item");
        var item = Named("A", "Projected");
        Set(indexer, "get_Type", new RefTypeSymbol(Named("A", "Original")));
        Set(indexer, "get_GetMethod", getter);
        Set(getter, "get_ReturnType", wrapped ? new RefTypeSymbol(item) : item);
        Assert.Same(item, ElementAccessBinding.ByRefElement(indexer));
    }

    private static ElementAccessExpressionSyntax Parse(string indices) =>
        SyntaxTree.ParseText($"let result = items[{indices}]").GetRoot().DescendantNodes().OfType<ElementAccessExpressionSyntax>().Single();

    private static ArrayTypeSymbol ArrayType(TypeSymbol item, int rank)
    {
        var type = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(type, "get_ElementType", item);
        Set(type, "get_Rank", rank);
        Set(type, "get_FixedLength", null);
        return type;
    }

    internal class Services : ElementAccessServices
    {
        public Services()
        {
            Set(Item, "get_Arity", 0);
            Set(Item, "get_SpecialType", SpecialType.System_Int32);
            SliceMethod = Method("Slice", SliceResult);
        }

        public NamedTypeSymbol Item { get; } = Named("System", "System.Int32");
        private TypeSymbol IndexType { get; } = Named("System", "System.Index");
        public TypeSymbol RangeType { get; } = Named("System", "System.Range");
        public TypeSymbol SliceResult { get; } = Named("A", "Slice");
        public TypeSymbol Offsets { get; } = Named("A", "Offsets");
        public MethodSymbol SliceMethod { get; }
        public List<string> Names { get; } = [];
        public List<BoundExpression> Values { get; } = [];
        public List<TypeSymbol> Temporaries { get; } = [];
        public bool FailIndices { get; init; }
        public TypeSymbol ObjectType => throw new InvalidOperationException();

        public BoundExpression BindIndex(ExpressionSyntax syntax)
        {
            var name = syntax.ToString();
            Names.Add(name);
            BoundExpression value = FailIndices ? new BoundErrorExpression(Item) : new BoundTypeExpression(name switch
            {
                "range" => RangeType,
                "index" => IndexType,
                _ => Item
            });
            Values.Add(value);
            return value;
        }

        public virtual BoundExpression ReadIndexer(BoundExpression receiver, BoundExpression[] arguments,
            SeparatedSyntaxList<ArgumentSyntax> syntax, SyntaxNode node) => throw new InvalidOperationException();

        public BoundExpression ConvertRange(BoundExpression range, TypeSymbol type, ExpressionSyntax syntax)
        {
            Assert.Same(RangeType, type);
            return range;
        }

        public MethodSymbol? ArraySlice(ArrayTypeSymbol array, TypeSymbol rangeType) => SliceMethod;

        public virtual RuntimeRangeSliceMembers? RuntimeSlice(TypeSymbol receiver, TypeSymbol range)
            => new(Method("Length", Item), Method("GetOffsetAndLength", Offsets), Field("Offset"), Field("Length"), SliceMethod);

        private FieldSymbol Field(string name)
        {
            var field = Make<FieldSymbol>(SymbolKind.Field, name);
            Set(field, "get_Type", Item);
            return field;
        }

        private static MethodSymbol Method(string name, TypeSymbol type)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_ReturnType", type);
            Set(type, "get_IsValueType", true);
            return method;
        }

        public LocalSymbol SliceTemp(TypeSymbol type, SyntaxNode syntax)
        {
            Temporaries.Add(type);
            var local = Make<LocalSymbol>(SymbolKind.Local, "slice");
            Set(local, "get_Type", type);
            return local;
        }
    }
}
