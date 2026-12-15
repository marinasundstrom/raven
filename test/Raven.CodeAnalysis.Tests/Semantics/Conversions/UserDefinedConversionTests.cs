using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class UserDefinedConversionTests
{
    private readonly SourceNamedTypeSymbol _source = Type("Source");
    private readonly SourceNamedTypeSymbol _target = Type("Target");
    private readonly Services _host = new();

    [Fact]
    public void ExactOperatorsOnDifferentOwnersAreAmbiguous()
    {
        Operator(_source, _source, _target);
        Operator(_target, _source, _target);
        Assert.False(Classify().Exists);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void RepeatedDiscoveryOfSameMethodDoesNotIntroduceAmbiguity(bool declared)
    {
        var method = Operator(declared ? _source : Type("Extensions"), _source, _target);
        _host.Methods = [method, method];
        var conversion = Classify();
        Assert.True(conversion.IsImplicit && conversion.IsUserDefined);
        Assert.Same(method, conversion.MethodSymbol);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CheckedPairReplacesOnlyOrdinaryExplicit(bool isChecked)
    {
        var ordinary = Operator(_source, _source, _target, "op_Explicit");
        var replacement = Operator(_source, _source, _target, "op_CheckedExplicit");
        var conversion = Classify(isChecked);
        Assert.True(conversion.IsExplicit && conversion.IsUserDefined);
        Assert.Same(isChecked ? replacement : ordinary, conversion.MethodSymbol);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ImplicitCandidateWinsRegardlessOfDiscoveryOrder(bool implicitFirst)
    {
        var implicitOwner = implicitFirst ? _source : _target;
        var explicitOwner = implicitFirst ? _target : _source;
        var wider = Type("Wider");
        _host.Allow(_source, wider);
        Operator(explicitOwner, _source, _target, "op_Explicit");
        Operator(explicitOwner, wider, _target, "op_Explicit");
        var expected = Operator(implicitOwner, wider, _target);
        Assert.Same(expected, Classify().MethodSymbol);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BetterInputIsMoreSpecificAndBetterOutputIsLessSpecific(bool compareInputs)
    {
        var narrow = Type("Narrow");
        var broad = Type("Broad");
        _host.Allow(narrow, broad);
        if (compareInputs)
        {
            _host.Allow(_source, narrow);
            _host.Allow(_source, broad);
            Operator(_target, broad, _target);
            var expected = Operator(_target, narrow, _target);
            Assert.Same(expected, Classify().MethodSymbol);
        }
        else
        {
            _host.Allow(narrow, _target);
            _host.Allow(broad, _target);
            Operator(_source, _source, narrow);
            var expected = Operator(_source, _source, broad);
            Assert.Same(expected, Classify().MethodSymbol);
        }
    }

    [Fact]
    public void OpposingAdvantagesHaveNoWinner()
    {
        var wider = Type("Wider");
        var narrower = Type("Narrower");
        _host.Allow(_source, wider);
        _host.Allow(narrower, _target);
        Operator(_source, _source, narrower);
        Operator(_target, wider, _target);
        Assert.False(Classify().Exists);
    }

    [Fact]
    public void UnionCaseMatchOnlyRelaxesInputApplicability()
    {
        var union = Type("Union");
        _host.Union = union;
        Operator(_source, union, Type("Wrong"));
        var expected = Operator(_target, union, _target);
        Assert.Same(expected, Classify().MethodSymbol);
    }

    private Conversion Classify(bool isChecked = false) => UserDefinedConversion.Classify(_host, _source, _target, isChecked);

    private static SourceNamedTypeSymbol Type(string name) =>
        new(name, null, TypeKind.Class, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);

    private static MethodSymbol Operator(NamedTypeSymbol owner, TypeSymbol parameter, TypeSymbol result, string name = "op_Implicit")
    {
        var method = new SourceMethodSymbol(name, result, [], owner, owner, null, [], [], true, MethodKind.Conversion);
        method.SetParameters([new SourceParameterSymbol("value", parameter, method, owner, null, [], [])]);
        return method;
    }

    private sealed class Services : UserDefinedConversionServices
    {
        private readonly List<(TypeSymbol Source, TypeSymbol Destination)> _allowed = [];
        internal MethodSymbol[] Methods { get; set; } = [];
        internal TypeSymbol? Union { get; set; }

        internal void Allow(TypeSymbol source, TypeSymbol destination) => _allowed.Add((source, destination));

        public Conversion ClassifyStandard(TypeSymbol source, TypeSymbol destination) =>
            ReferenceEquals(source, destination) || _allowed.Any(pair =>
                ReferenceEquals(pair.Source, source) && ReferenceEquals(pair.Destination, destination))
                ? new Conversion(isImplicit: true) : Conversion.None;

        public IEnumerable<MethodSymbol> Extensions(TypeSymbol source, TypeSymbol destination) => Methods;

        public bool MatchesUnionCase(TypeSymbol source, TypeSymbol parameter) => ReferenceEquals(parameter, Union);
    }
}
