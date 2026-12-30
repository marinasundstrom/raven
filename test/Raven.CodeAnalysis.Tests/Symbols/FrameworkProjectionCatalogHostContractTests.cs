using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class FrameworkProjectionCatalogHostContractTests
{
    [Fact]
    public void EmbeddedCatalogLookupPreservesFirstMatchAndExactNames()
    {
        using var stream = typeof(FrameworkProjectionCatalog).Assembly.GetManifestResourceStream(
            "Raven.CodeAnalysis.FrameworkProjections.standard.json");
        Assert.NotNull(stream);
        var entries = FrameworkProjectionCatalogReader.Read(stream!);
        Assert.NotEmpty(entries);
        foreach (var group in entries.GroupBy(entry => (entry.ReceiverType, entry.MemberName)))
        {
            var type = Receiver(group.Key.ReceiverType);
            Assert.True(FrameworkProjectionCatalog.TryGetStandard(type, group.Key.MemberName, out var descriptor));
            Assert.Equal(group.First().Id, descriptor!.Id);
            Assert.Equal(group.First().SourceSignature, descriptor.SourceSignature);
            Assert.False(FrameworkProjectionCatalog.TryGetStandard(type, group.Key.MemberName + "_missing", out var absent));
            Assert.Null(absent);
        }
    }

    [Fact]
    public void LookupIsStableAcrossConcurrentReadersAndRejectsWrongNamespace()
    {
        var type = Receiver("System.Int32");
        Parallel.For(0, 32, _ =>
        {
            Assert.True(FrameworkProjectionCatalog.TryGetStandard(type, "TryParse", out var descriptor));
            Assert.Equal("system.int32.tryparse.string.option.v1", descriptor!.Id);
        });
        Assert.False(FrameworkProjectionCatalog.TryGetStandard(Receiver("Example.Int32"), "TryParse", out var absent));
        Assert.Null(absent);
        Assert.False(FrameworkProjectionCatalog.TryGetStandard(type, "tryparse", out absent));
        Assert.Null(absent);
    }

    [Fact]
    public void StandardResolutionUsesCatalogAndServicesWithoutConcreteCompilation()
    {
        var services = new RejectingServices();
        var type = Receiver("System.Int32");
        var result = FrameworkProjectionCatalog.ResolveStandardMethods(services, type, "TryParse");
        Assert.Empty(result.Methods);
        Assert.NotEmpty(result.Failures);
        Assert.Contains(result.Failures, failure => failure.ProjectionId == "system.int32.tryparse.string.option.v1");
        Assert.All(result.Failures, failure => Assert.Equal("source framework signature does not match the catalog descriptor", failure.Reason));
        Assert.Equal(result.Failures.Length, services.Signatures.Count);
        Assert.Empty(FrameworkProjectionCatalog.GetStandardMethods(services, type, "missing"));
        Assert.Equal(result.Failures.Length, services.Signatures.Count);
    }

    private static NamedTypeSymbol Receiver(string metadataName)
    {
        var parts = metadataName.Split('.');
        NamespaceSymbol ns = new SourceNamespaceSymbol("", null, null, [], []);
        foreach (var part in parts.SkipLast(1))
            ns = new SourceNamespaceSymbol(part, ns, ns, [], []);
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, parts[^1]);
        Set(type, "get_ContainingNamespace", ns);
        return type;
    }

    private sealed class RejectingServices : FrameworkProjectionServices
    {
        public List<string> Signatures { get; } = [];
        public NamedTypeSymbol? GetTypeByMetadataName(string name) => throw new InvalidOperationException("Source mismatch must stop before adapter lookup.");
        public bool HasExactSourceSignature(NamedTypeSymbol receiverType, string expectedSignature)
        {
            Signatures.Add(expectedSignature);
            return false;
        }
        public bool HasExactProjectedSignature(MethodSymbol method, string expectedSignature) => throw new InvalidOperationException();
    }
}
