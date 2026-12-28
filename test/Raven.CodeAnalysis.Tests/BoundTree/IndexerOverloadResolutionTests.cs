using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IndexerOverloadResolutionTests
{
    [Fact]
    public void RejectedSignaturesBelongToOneLookupAndAreNotRetainedOnSuccess()
    {
        var host = new Services();
        var instance = host.Property(host.Item);
        var extension = host.Property(host.Item, host.Item);
        host.Instance = [instance];
        host.Extensions = [extension];

        var failure = host.Resolve(host.Wider);
        Assert.Null(failure.Indexer);
        Assert.Equal(1, host.InstanceLookups);
        Assert.Collection(failure.Rejected!, p => Assert.Same(instance, p), p => Assert.Same(extension, p));

        var success = host.Resolve(host.Item, host.Item);
        Assert.Same(extension, success.Indexer);
        Assert.Null(success.Rejected);
        Assert.Equal(2, host.InstanceLookups);
    }

    [Theory]
    [InlineData(TypeKind.Interface, TypeKind.Interface, true, false)]
    [InlineData(TypeKind.Interface, TypeKind.Interface, false, true)]
    [InlineData(TypeKind.TypeParameter, TypeKind.Interface, true, false)]
    [InlineData(TypeKind.TypeParameter, TypeKind.Interface, false, true)]
    [InlineData(TypeKind.TypeParameter, TypeKind.Class, false, false)]
    public void OnlyUnrelatedInheritedTiesStopLookup(TypeKind receiver, TypeKind owner, bool related, bool ambiguous)
    {
        var host = new Services();
        Set(host.Item, "get_TypeKind", receiver);
        var left = Make<NamedTypeSymbol>(SymbolKind.Type, "Left", owner);
        var right = Make<NamedTypeSymbol>(SymbolKind.Type, "Right", TypeKind.Interface);
        Set(left, "get_AllInterfaces", related ? ImmutableArray.Create(right) : ImmutableArray<NamedTypeSymbol>.Empty);
        Set(right, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        var first = host.Property(host.Item);
        var second = host.Property(host.Item);
        Set(first, "get_ContainingType", left);
        Set(second, "get_ContainingType", right);
        host.Instance = [first, second];
        var result = host.Resolve(host.Item);
        Assert.False(host.ExtensionsRequested);
        Assert.Equal(ambiguous, result.Ambiguous);
        if (!ambiguous)
            Assert.Same(first, result.Indexer);
        else
            Assert.Null(result.Indexer);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NormalFormBeatsExpansionEvenWithConversion(bool expandedFirst)
    {
        var host = new Services();
        var normal = host.Property(host.Wider);
        var expanded = host.Property(host.Array);
        host.Instance = expandedFirst ? [expanded, normal] : [normal, expanded];
        var result = host.Resolve(host.Item);
        Assert.Same(normal, result.Indexer);
        Assert.Same(host.Wider, Assert.Single(result.Arguments).Type);
        Assert.False(host.ExtensionsRequested);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(3)]
    public void ExpansionPacksOnlyTrailingArguments(int count)
    {
        var host = new Services();
        var property = host.Property(host.Item, host.Array);
        host.Extensions = [property];
        var result = host.Resolve(Enumerable.Repeat(host.Item, count + 1).ToArray());
        Assert.Same(property, result.Indexer);
        Assert.Same(host.Item, result.Arguments[0].Type);
        var collection = Assert.IsType<BoundCollectionExpression>(result.Arguments[1]);
        Assert.Same(property.Parameters[1], collection.CollectionSymbol);
        Assert.Equal(count, collection.Elements.Count());
        Assert.All(collection.Elements, e => Assert.Same(host.Item, e.Type));
    }

    [Fact]
    public void ArrayArgumentUsesNormalForm()
    {
        var host = new Services();
        host.Instance = [host.Property(host.Array)];
        var result = host.Resolve(host.Array);
        Assert.Same(host.Array, Assert.IsType<BoundTypeExpression>(Assert.Single(result.Arguments)).Type);
    }

    [Fact]
    public void RejectedElementLetsExtensionCompete()
    {
        var host = new Services();
        host.Instance = [host.Property(host.Array)];
        var alternative = host.Property(host.Item, host.Wider);
        host.Extensions = [alternative];
        Assert.Same(alternative, host.Resolve(host.Item, host.Wider).Indexer);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExtensionTieIsReportedOnlyIfNoBetterMatchFollows(bool better)
    {
        var host = new Services();
        var first = host.Property(host.Wider);
        var second = host.Property(host.Wider);
        var exact = host.Property(host.Item);
        host.Extensions = better ? [first, second, exact] : [first, second];
        var result = host.Resolve(host.Item);
        Assert.Equal(!better, result.Ambiguous);
        if (better)
        {
            Assert.Same(exact, result.Indexer);
            Assert.Null(host.Tie);
        }
        else
        {
            Assert.Null(result.Indexer);
            Assert.Same(first, host.Tie?.First);
            Assert.Same(second, host.Tie?.Second);
        }
    }

    private sealed class Services : IndexerOverloadServices
    {
        public TypeSymbol Item { get; } = Named("Example", "Example.Item");
        public TypeSymbol Wider { get; } = Named("Example", "Example.Wider");
        public ArrayTypeSymbol Array { get; } = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        public PropertySymbol[] Instance { get; set; } = [];
        public PropertySymbol[] Extensions { get; set; } = [];
        public bool ExtensionsRequested { get; private set; }
        public (PropertySymbol First, PropertySymbol Second)? Tie { get; private set; }

        public Services() => Set(Array, "get_ElementType", Item);

        public PropertySymbol Property(params TypeSymbol[] types)
        {
            var property = Make<PropertySymbol>(SymbolKind.Property, "Item");
            var parameters = types.Select(type =>
            {
                var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "index");
                Set(parameter, "get_Type", type);
                Set(parameter, "get_IsVarParams", ReferenceEquals(type, Array));
                return parameter;
            }).ToImmutableArray();
            Set(property, "get_Parameters", parameters);
            return property;
        }

        public IndexerResolution Resolve(params TypeSymbol[] types)
        {
            var indices = string.Join(", ", Enumerable.Repeat("i", types.Length));
            var syntax = SyntaxTree.ParseText($"let x = box[{indices}]").GetRoot()
                .DescendantNodes().OfType<ElementAccessExpressionSyntax>().Single();
            BoundExpression[] arguments = types.Select(type => (BoundExpression)new BoundTypeExpression(type)).ToArray();
            return IndexerOverloadResolution.Resolve(this, Item, arguments, syntax.ArgumentList.Arguments, false, false);
        }

        public int InstanceLookups { get; private set; }

        public List<PropertySymbol> InstanceCandidates(TypeSymbol type, bool setter, bool getter)
        {
            InstanceLookups++;
            return [.. Instance];
        }

        public void AppendExtensions(List<PropertySymbol> candidates, TypeSymbol type, bool setter, bool getter)
        {
            ExtensionsRequested = true;
            candidates.AddRange(Extensions);
        }

        public bool AcceptsArray(TypeSymbol type, BoundExpression argument) => ReferenceEquals(type, argument.Type);

        public BoundExpression? ConvertArgument(BoundExpression argument, TypeSymbol type, ExpressionSyntax syntax,
            bool expanded, out bool identity)
        {
            identity = ReferenceEquals(argument.Type, type);
            if (identity)
                return argument;
            return ReferenceEquals(type, Wider) ? new BoundTypeExpression(type) : null;
        }

        public void Ambiguous(PropertySymbol first, PropertySymbol second, bool setter, SeparatedSyntaxList<ArgumentSyntax> syntax)
            => Tie = (first, second);
    }
}
