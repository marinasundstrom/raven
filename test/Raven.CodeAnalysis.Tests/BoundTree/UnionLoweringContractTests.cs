using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class UnionLoweringContractTests
{
    private sealed class Host : BoundTreeRewriter, ConversionLoweringServices
    {
        public List<BoundExpression> Visits { get; } = [];
        public BoundExpression? Replace { get; init; }
        public BoundExpression? Replacement { get; init; }
        public Conversion? ArgumentConversion { get; init; }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is not null)
                Visits.Add(node);
            return ReferenceEquals(node, Replace) ? Replacement : node;
        }

        public BoundExpression? TryRewriteExpressionTree(BoundConversionExpression node, BoundFunctionExpression lambda)
            => throw new InvalidOperationException();

        public Conversion ClassifyArgument(TypeSymbol source, TypeSymbol destination)
            => ArgumentConversion ?? throw new InvalidOperationException();
    }

    private static MethodSymbol Constructor(NamedTypeSymbol owner, params TypeSymbol[] types)
    {
        var ctor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(ctor, "get_ContainingType", owner);
        Set(ctor, "get_IsStatic", false);
        Set(ctor, "get_Parameters", types.Select(type =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(parameter, "get_Type", type);
            return parameter;
        }).ToImmutableArray());
        return ctor;
    }

    private static UnionCaseTypeSymbol Case(string name = "Ok")
    {
        var type = Make<UnionCaseTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(type, "get_IsUnionCase", true);
        Set(type, "get_Ordinal", 0);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        return type;
    }

    private static NamedTypeSymbol Unit()
    {
        var unit = Named("Core", "Unit");
        Set(unit, "get_SpecialType", SpecialType.System_Unit);
        return unit;
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void UnitElisionWorksWithAndWithoutSelectedConstructor(bool selected, bool lowering)
    {
        var type = Case();
        var unit = Unit();
        var ctor = Constructor(type, unit);
        if (!selected)
            Set(type, "get_Constructors", ImmutableArray.Create(ctor));

        var input = new BoundUnionCaseExpression(type, type, selected ? ctor : null, default);
        var creation = UnionLowering.CreateCase(input, lowering ? new Host() : null);

        Assert.Same(ctor, creation.Constructor);
        Assert.Same(unit, Assert.IsType<BoundUnitExpression>(Assert.Single(creation.Arguments)).Type);
    }

    [Fact]
    public void EmptyCaseSkipsStaticConstructorsAndPrefersParameterlessOverUnit()
    {
        var type = Case();
        var initializer = Constructor(type);
        Set(initializer, "get_IsStatic", true);
        var empty = Constructor(type);
        Set(type, "get_Constructors", ImmutableArray.Create(initializer, Constructor(type, Unit()), empty));
        ((IdentityProxy)type).ReadOnce.Add("get_Constructors");

        var creation = UnionLowering.TryCreateEmpty(type)!;

        Assert.Same(empty, creation.Constructor);
        Assert.Empty(creation.Arguments);
    }

    [Fact]
    public void OrdinaryPayloadDoesNotSupportElision()
    {
        var type = Case();
        Set(type, "get_Constructors", ImmutableArray.Create(Constructor(type, Named("Core", "Item"))));
        Assert.Null(UnionLowering.TryCreateEmpty(type));
    }

    [Fact]
    public void CarrierWrapsTheRewrittenCaseOnceWithoutChangingOriginalArguments()
    {
        var type = Case();
        var union = Named("Example", "Result");
        Set(union, "get_IsUnionCase", false);
        var carrier = Constructor(union, type);
        Set(union, "get_Constructors", ImmutableArray.Create(carrier));
        var payload = Named("Example", "Item");
        var first = new BoundDefaultValueExpression(payload);
        var second = new BoundDefaultValueExpression(payload);
        var replacement = new BoundDefaultValueExpression(payload);
        var node = new BoundUnionCaseExpression(union, type, Constructor(type, payload, payload), [first, second]);
        var host = new Host { Replace = second, Replacement = replacement };

        var creation = UnionLowering.CreateCase(node, host);

        Assert.Same(carrier, creation.Constructor);
        var inner = Assert.IsType<BoundObjectCreationExpression>(Assert.Single(creation.Arguments));
        Assert.Same(node.CaseConstructor, inner.Constructor);
        Assert.Equal<BoundExpression>([first, replacement], inner.Arguments);
        Assert.Equal<BoundExpression>([first, second], host.Visits);
        Assert.Same(second, node.Arguments[1]);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingCarrierUsesTheProjectedCaseOrdinal(bool openTarget)
    {
        var definition = Case("Original");
        var projected = Case("Projected");
        var other = Case("Other");
        Set(other, "get_Ordinal", 1);
        var concrete = Make<UnionSymbol>(SymbolKind.Type, "Result", TypeKind.Class);
        Set(concrete, "get_DeclaredCaseTypes", ImmutableArray.Create(other, projected));
        var constructor = Constructor(concrete, projected);
        Set(concrete, "get_Constructors", ImmutableArray.Create(constructor));
        Set(definition, "get_Union", concrete);
        var target = openTarget ? Named("Example", "Open") : concrete;
        if (openTarget)
        {
            Set(target, "get_IsGenericType", true);
            Set(target, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(Parameter("T", 0)));
        }

        var input = new BoundDefaultValueExpression(definition);
        var node = new BoundConversionExpression(input, target, new Conversion(isDiscriminatedUnion: true));
        var host = new Host { ArgumentConversion = Conversion.None };

        var result = Assert.IsType<BoundObjectCreationExpression>(UnionLowering.RewriteConversion(node, host, host));

        Assert.Same(constructor, result.Constructor);
        Assert.Same(input, Assert.Single(result.Arguments));
    }

    [Fact]
    public void SelectedCarrierMaterializesBareCaseWithoutSearchingAgain()
    {
        var type = Case();
        var empty = Constructor(type);
        Set(type, "get_Constructors", ImmutableArray.Create(empty));
        var union = Named("Example", "Choice");
        var ctor = Constructor(union, type);
        var conversion = new Conversion(isDiscriminatedUnion: true, constructorSymbol: ctor);
        var node = new BoundConversionExpression(new BoundTypeExpression(type), union, conversion);
        var host = new Host();

        var result = Assert.IsType<BoundObjectCreationExpression>(UnionLowering.RewriteConversion(node, host, host));

        Assert.Same(ctor, result.Constructor);
        Assert.Same(empty, Assert.IsType<BoundObjectCreationExpression>(Assert.Single(result.Arguments)).Constructor);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyImplicitArgumentConversionsAreApplied(bool implicitConversion)
    {
        var source = Named("Example", "One");
        var destination = Named("Example", "Two");
        var union = Named("Example", "Choice");
        var value = new BoundDefaultValueExpression(source);
        var conversion = new Conversion(isDiscriminatedUnion: true, constructorSymbol: Constructor(union, destination));
        var node = new BoundConversionExpression(value, union, conversion);
        var host = new Host { ArgumentConversion = new Conversion(isImplicit: implicitConversion, isReference: true) };

        var result = Assert.IsType<BoundObjectCreationExpression>(UnionLowering.RewriteConversion(node, host, host));
        var argument = Assert.Single(result.Arguments);
        if (implicitConversion)
            Assert.Same(destination, Assert.IsType<BoundConversionExpression>(argument).Type);
        else
            Assert.Same(value, argument);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnresolvedMemberConversionPreservesFlagsAndIdentity(bool rewrite)
    {
        var type = Named("Example", "Value");
        Set(type, "get_IsUnionCase", false);
        var union = Named("Example", "Choice");
        Set(union, "get_Constructors", ImmutableArray<MethodSymbol>.Empty);
        var input = new BoundDefaultValueExpression(type);
        var conversion = new Conversion(isDiscriminatedUnion: true);
        var node = new BoundConversionExpression(input, union, conversion, isNullableSuppression: true, isChecked: true);
        var host = new Host { Replace = input, Replacement = rewrite ? new BoundDefaultValueExpression(type) : input };

        var result = Assert.IsType<BoundConversionExpression>(UnionLowering.RewriteConversion(node, host, host));

        Assert.Equal(!rewrite, ReferenceEquals(node, result));
        Assert.Same(host.Replacement, result.Expression);
        Assert.True(result.IsChecked);
        Assert.True(result.IsNullableSuppression);
    }
}
