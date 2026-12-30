using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class FrameworkProjectionResolutionContractTests
{
    [Theory]
    [InlineData("source", "source framework signature does not match the catalog descriptor")]
    [InlineData("missing", "bridge container 'Bridge' was not found")]
    [InlineData("id", "no bridge carries the matching projection ID")]
    [InlineData("duplicate", "multiple bridges carry the same projection ID")]
    [InlineData("assembly", "bridge signature does not match the catalog descriptor")]
    [InlineData("signature", "bridge signature does not match the catalog descriptor")]
    [InlineData("container-arity", "bridge generic arity does not match the catalog receiver")]
    [InlineData("constructed", "constructed bridge does not contain the validated adapter")]
    [InlineData("method-arity", "bridge method generic arity does not match the catalog receiver")]
    [InlineData("receiver", "bridge receiver does not match the catalog receiver")]
    public void FailuresRemainExplicitAndDoNotProduceProjectedMethods(string scenario, string reason)
    {
        var fixture = new Fixture();
        switch (scenario)
        {
            case "source": fixture.Services.SourceMatches = false; break;
            case "missing": fixture.Services.Container = null; break;
            case "id": Set(fixture.Adapter, "GetAttributes", ImmutableArray<AttributeData>.Empty); break;
            case "duplicate": Set(fixture.Container, "GetMembers", ImmutableArray.Create<Symbol>(fixture.Adapter, fixture.Adapter)); break;
            case "assembly": Set(fixture.Adapter, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Other")); break;
            case "signature": fixture.Services.ProjectedMatches = false; break;
            case "container-arity": Set(fixture.Container, "get_Arity", 1); break;
            case "constructed":
                Set(fixture.Container, "get_Arity", 1);
                Set(fixture.Receiver, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(fixture.Receiver));
                var empty = Type("Empty");
                Set(empty, "GetMembers", ImmutableArray<Symbol>.Empty);
                Set(fixture.Container, "Construct", empty);
                break;
            case "method-arity":
                Set(fixture.Adapter, "get_IsGenericMethod", true);
                Set(fixture.Adapter, "get_Arity", 1);
                break;
            case "receiver": Set(fixture.Parameter, "get_Type", Type("Other")); break;
        }
        var result = fixture.Resolve();
        Assert.Empty(result.Methods);
        Assert.Equal(new FrameworkProjectionFailure("id", reason), Assert.Single(result.Failures));
    }

    [Fact]
    public void SuccessfulResolutionProjectsAdapterWithoutChangingItsParameters()
    {
        var fixture = new Fixture();
        var result = fixture.Resolve();
        Assert.Empty(result.Failures);
        var projected = Assert.IsType<ProjectedMethodSymbol>(Assert.Single(result.Methods));
        Assert.Same(fixture.Adapter, projected.AdapterMethod);
        Assert.Same(fixture.Receiver, projected.ContainingType);
        Assert.Empty(projected.Parameters);
        Assert.Single(fixture.Adapter.Parameters);
        Assert.Equal("source", fixture.Services.SourceSignature);
        Assert.Equal("projected", fixture.Services.ProjectedSignature);
    }

    [Fact]
    public void GenericContainersAndMethodsUseReceiverArgumentsInOrder()
    {
        var fixture = new Fixture();
        var argument = Type("Argument");
        Set(fixture.Receiver, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(argument));
        Set(fixture.Container, "get_Arity", 1);
        var constructedContainer = Type("Constructed");
        var constructedAdapter = Make<MethodSymbol>(SymbolKind.Method, "Parse");
        Set(constructedAdapter, "get_OriginalDefinition", fixture.Adapter);
        Set(constructedAdapter, "get_IsGenericMethod", true);
        Set(constructedAdapter, "get_Arity", 1);
        Set(constructedAdapter, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(argument, Assert.Single((TypeSymbol[])args![0]!));
            return fixture.Adapter;
        }));
        Set(constructedContainer, "GetMembers", ImmutableArray.Create<Symbol>(constructedAdapter));
        Set(fixture.Container, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(argument, Assert.Single((TypeSymbol[])args![0]!));
            return constructedContainer;
        }));
        var result = fixture.Resolve();
        Assert.Empty(result.Failures);
        Assert.Same(fixture.Adapter, Assert.IsType<ProjectedMethodSymbol>(Assert.Single(result.Methods)).AdapterMethod);
    }

    [Fact]
    public void MemberAndReceiverFilteringPrecedesHostLookup()
    {
        var fixture = new Fixture();
        Assert.Empty(fixture.Resolve("parse").Methods);
        Assert.Null(fixture.Services.SourceSignature);
        Set(fixture.Receiver, "get_MetadataName", "Other");
        Assert.Empty(fixture.Resolve().Failures);
        Assert.Null(fixture.Services.SourceSignature);
        var parameter = Parameter("T", 0);
        Assert.Empty(FrameworkProjectionResolver.Resolve(fixture.Services, [fixture.Descriptor], parameter).Methods);
        Assert.Null(fixture.Services.SourceSignature);
    }

    [Fact]
    public void ConstructedReceiverMatchesItsOriginalDefinition()
    {
        var fixture = new Fixture();
        var definition = Type("Receiver");
        Set(fixture.Receiver, "get_OriginalDefinition", definition);
        Set(fixture.Receiver, "get_MetadataName", "ReceiverOfInt");
        Assert.Single(fixture.Resolve().Methods);
        Assert.Same(definition, fixture.Services.SourceType);
    }

    [Fact]
    public void ProjectionAttributeUsesExactIdentityAndOrdinalId()
    {
        var fixture = new Fixture();
        Assert.True(FrameworkProjectionResolver.IsProjectionAdapter(fixture.Adapter));
        Assert.Empty(FrameworkProjectionResolver.Resolve(fixture.Services,
            [fixture.Descriptor with { Id = "ID" }], fixture.Receiver).Methods);
        var attribute = Assert.Single(fixture.Adapter.GetAttributes());
        Set(attribute.AttributeClass, "get_MetadataName", "OtherAttribute");
        Assert.False(FrameworkProjectionResolver.IsProjectionAdapter(fixture.Adapter));
    }

    private sealed class Fixture
    {
        internal NamedTypeSymbol Receiver { get; } = Type("Receiver");
        internal NamedTypeSymbol Container { get; } = Type("Bridge");
        internal MethodSymbol Adapter { get; } = Make<MethodSymbol>(SymbolKind.Method, "Parse");
        internal ParameterSymbol Parameter { get; } = Make<ParameterSymbol>(SymbolKind.Parameter, "self");
        internal FrameworkProjectionDescriptor Descriptor { get; } = new("id", "Receiver", "Parse", "source", "Bridge", "projected", "test", []);
        internal Services Services { get; }

        internal Fixture()
        {
            Set(Parameter, "get_Type", Receiver);
            Set(Adapter, "get_Parameters", ImmutableArray.Create(Parameter));
            Set(Adapter, "get_MethodKind", MethodKind.Ordinary);
            Set(Adapter, "get_IsExtensionMethod", true);
            Set(Adapter, "get_IsGenericMethod", false);
            Set(Adapter, "get_DeclaredAccessibility", Accessibility.Public);
            Set(Adapter, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Raven.Core"));
            Set(Container, "GetMembers", ImmutableArray.Create<Symbol>(Adapter));
            var attribute = Type("FrameworkProjectionAttribute");
            NamespaceSymbol ns = new SourceNamespaceSymbol("", Adapter, null, [], []);
            foreach (var part in new[] { "System", "Runtime", "CompilerServices" })
                ns = new SourceNamespaceSymbol(part, ns, ns, [], []);
            Set(attribute, "get_ContainingNamespace", ns);
            Set(Adapter, "GetAttributes", ImmutableArray.Create(new AttributeData(attribute, Adapter,
                [TypedConstant.CreatePrimitive(null, "id")], [], null)));
            Services = new Services { Container = Container };
        }

        internal FrameworkProjectionResolution Resolve(string? memberName = null)
            => FrameworkProjectionResolver.Resolve(Services, [Descriptor], Receiver, memberName);
    }

    private sealed class Services : FrameworkProjectionServices
    {
        internal NamedTypeSymbol? Container { get; set; }
        internal bool SourceMatches { get; set; } = true;
        internal bool ProjectedMatches { get; set; } = true;
        internal string? SourceSignature { get; private set; }
        internal string? ProjectedSignature { get; private set; }
        internal NamedTypeSymbol? SourceType { get; private set; }
        public NamedTypeSymbol? GetTypeByMetadataName(string name) { Assert.Equal("Bridge", name); return Container; }
        public bool HasExactSourceSignature(NamedTypeSymbol type, string signature)
        {
            SourceType = type;
            SourceSignature = signature;
            return SourceMatches;
        }
        public bool HasExactProjectedSignature(MethodSymbol method, string signature)
        {
            ProjectedSignature = signature;
            return ProjectedMatches;
        }
    }

    private static NamedTypeSymbol Type(string name)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(type, "get_Arity", 0);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        return type;
    }
}
