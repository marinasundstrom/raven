using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class SynthesizedMethodBodyCacheTests
{
    [Theory]
    [InlineData(BoundTreeView.Original)]
    [InlineData(BoundTreeView.Lowered)]
    public void EitherRequestOrderReusesBothBodies(BoundTreeView first)
    {
        var compilation = Compilation.Create("Bodies");
        var method = Method();
        var services = new Services();
        var result = compilation.GetSynthesizedMethodBody(services, method, first);
        Assert.Same(first == BoundTreeView.Original ? services.Original : services.Lowered, result);
        Assert.Same(services.Original, compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Original));
        Assert.Same(services.Lowered, compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Lowered));
        Assert.Same(services.Lowered, compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Lowered));
        Assert.Equal(1, services.Creations);
        Assert.Equal(1, services.Lowerings);
    }

    [Fact]
    public void MissingBodiesAreNotCachedOrLowered()
    {
        var compilation = Compilation.Create("Bodies");
        var services = new Services { Original = null };
        var method = Method();
        Assert.Null(compilation.GetSynthesizedMethodBody(services, null, BoundTreeView.Original));
        Assert.Equal(0, services.Creations);
        Assert.Null(compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Lowered));
        Assert.Equal(0, services.Lowerings);
        services.Original = new BoundBlockStatement([]);
        Assert.Same(services.Original, compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Original));
        Assert.Equal(2, services.Creations);
    }

    [Theory]
    [InlineData(BoundTreeView.Both)]
    [InlineData((BoundTreeView)99)]
    public void SingleBodyRejectsAnInvalidViewBeforeLookup(BoundTreeView view)
    {
        var compilation = Compilation.Create("Bodies");
        var method = Method();
        var services = new Services();
        Assert.Throws<ArgumentOutOfRangeException>("view", () => compilation.GetSynthesizedMethodBody(services, method, view));
        Assert.Equal(0, services.Creations);
        compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Original);
        Assert.Throws<ArgumentOutOfRangeException>("view", () => compilation.GetSynthesizedMethodBody(services, method, view));
        Assert.Equal(0, services.Lowerings);
    }

    [Fact]
    public void ReentrantCreationLowersTheFirstPublishedBody()
    {
        var compilation = Compilation.Create("Bodies");
        var method = Method();
        var services = new Services();
        var published = new BoundBlockStatement([]);
        services.DuringCreation = () =>
        {
            services.Original = published;
            Assert.Same(published, compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Original));
        };

        Assert.Same(services.Lowered, compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Lowered));
        Assert.Same(published, compilation.GetSynthesizedMethodBody(services, method, BoundTreeView.Original));
        Assert.Equal(2, services.Creations);
        Assert.Equal(1, services.Lowerings);
    }

    private static SourceMethodSymbol Method()
    {
        var result = Make<NamedTypeSymbol>(SymbolKind.Type, "Int32", TypeKind.Struct);
        Set(result, "get_SpecialType", SpecialType.System_Int32);
        return new SourceMethodSymbol("Run", result, [], Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], []);
    }

    private sealed class Services : SynthesizedMethodBodyServices
    {
        internal BoundBlockStatement? Original { get; set; } = new([]);
        internal BoundBlockStatement Lowered { get; } = new([]);
        internal int Creations { get; private set; }
        internal int Lowerings { get; private set; }
        internal Action? DuringCreation { get; set; }

        public BoundBlockStatement? CreateBody(MethodSymbol method)
        {
            Creations++;
            var original = Original;
            var callback = DuringCreation;
            DuringCreation = null;
            callback?.Invoke();
            return original;
        }

        public BoundBlockStatement LowerBody(MethodSymbol method, BoundBlockStatement original)
        {
            Lowerings++;
            Assert.Same(Original, original);
            return Lowered;
        }
    }
}
