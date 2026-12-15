using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class CompilationConversionTests
{
    private readonly SourceNamedTypeSymbol _source = Type("Source");
    private readonly SourceNamedTypeSymbol _target = Type("Target");
    private readonly Services _services = new();

    [Fact]
    public void ConcurrentReadersShareOneClassifierPerCompilation()
    {
        CompilationConversions? first = null;
        CompilationConversions? second = null;
        var readers = new CompilationConversions[32];
        Parallel.For(0, readers.Length, i =>
            readers[i] = CompilationConversions.GetOrCreate(ref first, _services));

        Assert.NotNull(first);
        Assert.All(readers, reader => Assert.Same(first, reader));
        Assert.NotSame(first, CompilationConversions.GetOrCreate(ref second, _services));
    }

    [Fact]
    public void MissingEndpointsDoNotStartLookup()
    {
        var conversions = new CompilationConversions(_services);
        Assert.False(conversions.ClassifyConversion(null!, _target).Exists);
        Assert.False(conversions.ClassifyConversion(_source, null!).Exists);
        Assert.False(conversions.ClassifyCheckedConversion(null!, _target).Exists);
        Assert.False(conversions.ClassifyCheckedConversion(_source, null!).Exists);
        Assert.Equal(0, _services.Queries);
    }

    [Fact]
    public void CompletedDeclarationsReplaceProvisionalMisses()
    {
        _services.SourceDeclarationsComplete = false;
        var conversions = new CompilationConversions(_services);
        Assert.False(conversions.ClassifyConversion(_source, _target).Exists);

        var owner = Type("Extensions");
        var expected = Operator(owner, "op_Implicit");
        _services.Containers = () => [owner];
        _services.SourceDeclarationsComplete = true;
        Assert.Same(expected, conversions.ClassifyConversion(_source, _target).MethodSymbol);
        var queries = _services.Queries;
        Assert.Same(expected, conversions.ClassifyConversion(_source, _target).MethodSymbol);
        Assert.Equal(queries, _services.Queries);
        Assert.False(conversions.ClassifyConversion(_source, _target, includeUserDefined: false).Exists);
    }

    [Fact]
    public void RecursiveExtensionLookupCannotPublishAnIncompleteAnswer()
    {
        var conversions = new CompilationConversions(_services);
        var owner = Type("Extensions");
        var expected = Operator(owner, "op_Implicit");
        var calls = 0;
        _services.Containers = () =>
        {
            calls++;
            Assert.False(conversions.ClassifyConversion(_source, _target).Exists);
            return [owner];
        };
        Assert.Same(expected, conversions.ClassifyConversion(_source, _target).MethodSymbol);
        Assert.Same(expected, conversions.ClassifyConversion(_source, _target).MethodSymbol);
        Assert.Equal(1, calls);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CheckedAndOrdinaryOperatorsRemainIndependent(bool checkedFirst)
    {
        var conversions = new CompilationConversions(_services);
        var ordinary = Operator(_source, "op_Explicit");
        var replacement = Operator(_source, "op_CheckedExplicit");
        for (var i = 0; i < 3; i++)
        {
            var isChecked = (i % 2 == 0) == checkedFirst;
            var conversion = isChecked
                ? conversions.ClassifyCheckedConversion(_source, _target)
                : conversions.ClassifyConversion(_source, _target);
            Assert.Same(isChecked ? replacement : ordinary, conversion.MethodSymbol);
        }
    }

    private MethodSymbol Operator(NamedTypeSymbol owner, string name)
    {
        var method = new SourceMethodSymbol(name, _target, [], owner, owner, null, [], [], true, MethodKind.Conversion);
        method.SetParameters([new SourceParameterSymbol("value", _source, method, owner, null, [], [])]);
        return method;
    }

    private static SourceNamedTypeSymbol Type(string name) =>
        new(name, null, TypeKind.Class, Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);

    private sealed class Services : CompilationConversionServices
    {
        private readonly NamedTypeSymbol _object = Type("Object");
        internal Func<IEnumerable<NamedTypeSymbol>> Containers { get; set; } = () => [];
        internal int Queries { get; private set; }
        public bool SourceDeclarationsComplete { get; set; } = true;
        public bool UseGraphemeChar => false;
        public bool AllowArrayCovariance => true;
        public bool SupportsFunctionReturnTypeProjection => false;
        public string? ErasedValueCarrierMetadataName => null;

        public NamedTypeSymbol GetSpecialType(SpecialType specialType)
        {
            Queries++;
            Assert.Equal(SpecialType.System_Object, specialType);
            return _object;
        }

        public IEnumerable<NamedTypeSymbol> GetExtensionConversionContainers() => Containers();
    }
}
