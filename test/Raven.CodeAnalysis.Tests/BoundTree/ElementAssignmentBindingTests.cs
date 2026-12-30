using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ElementAssignmentBindingTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ArrayWriteBindsIndicesOnceAndReusesSuppliedValue(bool supplied)
    {
        var host = new Services();
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_ElementType", host.Item);
        Set(array, "get_Rank", 2);
        var value = supplied ? new BoundTypeExpression(host.Item) : null;
        var store = Assert.IsType<BoundArrayAssignmentExpression>(host.Bind(array, false, value));
        Assert.Equal(new[] { "i", "j" }, host.Names);
        Assert.Equal(supplied ? 0 : 1, host.RightCount);
        Assert.Same(host.Item, host.Target);
        Assert.Same(value ?? host.Operand, store.Right);
    }

    [Fact]
    public void InvalidRankDoesNotBindValue()
    {
        var host = new Services();
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        Set(array, "get_ElementType", host.Item);
        Set(array, "get_Rank", 1);
        Set(array, "get_FixedLength", null);
        Assert.IsType<BoundErrorExpression>(host.Bind(array, true));
        Assert.Equal("RAV0021", Assert.Single(host.Diagnostics.AsEnumerable()).Id);
        Assert.Equal(0, host.RightCount);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndexerWritesRequestGetterOnlyForCompoundAssignment(bool compound)
    {
        var host = new Services();
        var store = Assert.IsType<BoundIndexerAssignmentExpression>(host.Bind(host.Owner, compound));
        Assert.Same(host.Property, store.Left.Indexer);
        Assert.Equal((true, compound), Assert.Single(host.Requests));
        Assert.Same(host.Item, host.Target);
        Assert.Equal(1, host.RightCount);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void WritableReferenceUsesElementTypeAndCapturesOnlyForCompoundAssignment(bool compound)
    {
        var host = new Services();
        var reference = new RefTypeSymbol(host.Item);
        var getter = Make<MethodSymbol>(SymbolKind.Method, "get_Item");
        Set(getter, "get_ReturnType", reference);
        Set(getter, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        Set(host.Property, "get_Type", reference);
        Set(host.Property, "get_GetMethod", getter);
        Set(host.Property, "get_SetMethod", null);
        var result = host.Bind(host.Owner, compound);
        Assert.Same(host.Item, host.Target);
        Assert.Equal(1, host.RightCount);
        Assert.True(host.Diagnostics.IsEmpty);
        if (compound)
        {
            Assert.Same(reference, Assert.Single(host.Temporaries));
            Assert.IsType<BoundDereferenceExpression>(host.Input);
        }
        else
        {
            Assert.Empty(host.Temporaries);
            Assert.Same(host.Item, Assert.IsType<BoundByRefAssignmentExpression>(result).ElementType);
        }
    }

    [Fact]
    public void AmbiguitySuppressesRetryAndValueBinding()
    {
        var host = new Services { Ambiguous = true };
        var error = Assert.IsType<BoundErrorExpression>(host.Bind(host.Owner, false));
        Assert.Equal(BoundExpressionReason.Ambiguous, error.Reason);
        Assert.Same(host.ErrorType, error.Type);
        Assert.Single(host.Requests);
        Assert.Equal(0, host.RightCount);
    }

    [Fact]
    public void ExtensionCompoundAssignmentCapturesReceiverAndIndicesInOrder()
    {
        var host = new Services();
        Set(host.Property, "get_IsExtensionProperty", true);
        host.Bind(host.Owner, true);
        Assert.Equal(new TypeSymbol[] { host.Owner, host.Item, host.Item }, host.Temporaries);
        Assert.Equal(1, host.RightCount);
    }

    internal sealed class Services : ElementAccessBindingTests.Services, ElementAssignmentServices, BoundNodeTypeProvider
    {
        public Services()
        {
            Factory = new BoundNodeFactory(this);
            var setter = Make<MethodSymbol>(SymbolKind.Method, "set_Item");
            Set(setter, "get_MethodKind", MethodKind.PropertySet);
            Set(Property, "get_Type", Item);
            Set(Property, "get_SetMethod", setter);
            Set(Property, "get_IsExtensionProperty", false);
        }

        public NamedTypeSymbol Owner { get; } = Named("A", "Owner");
        public PropertySymbol Property { get; } = Make<PropertySymbol>(SymbolKind.Property, "Item");
        public BoundNodeFactory Factory { get; }
        public TypeSymbol ErrorType => ErrorTypeSymbol;
        public NamedTypeSymbol UnitTypeSymbol { get; } = Named("A", "Unit");
        public TypeSymbol NullTypeSymbol => throw new InvalidOperationException();
        public TypeSymbol ErrorTypeSymbol { get; } = Named("A", "Error");
        public DiagnosticBag Diagnostics { get; } = new();
        public TypeSymbol IntegerType => Item;
        public int RightCount { get; private set; }
        public bool Ambiguous { get; init; }
        public BoundExpression? Operand { get; private set; }
        public TypeSymbol? Target { get; private set; }
        public BoundExpression? Input { get; private set; }
        public List<(bool, bool)> Requests { get; } = [];

        public BoundExpression Bind(TypeSymbol type, bool compound, BoundExpression? supplied = null)
        {
            var syntax = SyntaxTree.ParseText("items[i, j] = value").GetRoot()
                .DescendantNodes().OfType<ElementAccessExpressionSyntax>().Single();
            return ElementAssignmentBinding.Bind(this, Diagnostics, new BoundTypeExpression(type), syntax,
                syntax.Expression, syntax, compound ? SyntaxKind.PlusEqualsToken : SyntaxKind.EqualsToken,
                compound ? SyntaxKind.PlusToken : SyntaxKind.None, supplied);
        }

        public IndexerResolution OrdinaryIndexer(TypeSymbol type, BoundExpression[] arguments,
            SeparatedSyntaxList<ArgumentSyntax> syntax, bool setter, bool getter)
        {
            Requests.Add((setter, getter));
            return new IndexerResolution(Ambiguous ? null : Property, arguments, null, null, Ambiguous);
        }

        public bool Accessible(Symbol symbol) => true;
        public bool IsIndex(TypeSymbol type) => false;
        public LocalSymbol ReferenceTemp(TypeSymbol type, SyntaxNode syntax) => SliceTemp(type, syntax);
        public LocalSymbol IndexTemp(TypeSymbol type, SyntaxNode syntax) => SliceTemp(type, syntax);

        public BoundExpression? InstanceAssignment(BoundArrayAccessExpression access, ExpressionSyntax right,
            ElementAccessExpressionSyntax syntax, SyntaxKind op) => null;

        public BoundExpression Right(ExpressionSyntax syntax, TypeSymbol target, SyntaxKind binary)
        {
            RightCount++;
            Assert.Same(Item, target);
            return Operand = new BoundTypeExpression(target);
        }

        public BoundExpression Value(BoundExpression left, BoundExpression right, TypeSymbol target,
            SyntaxKind binary, ExpressionSyntax syntax)
        {
            Target = target;
            Input = left;
            return right;
        }

        public BoundIndexerAccessExpression Access(BoundExpression receiver, IndexerResolution resolution,
            PropertySymbol indexer, SyntaxNode syntax) => new(receiver, resolution.Arguments, indexer);
    }
}
