using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PENamedTypeContractTests
{
    [Theory]
    [InlineData(typeof(object), TypeKind.Class, false)]
    [InlineData(typeof(string), TypeKind.Class, false)]
    [InlineData(typeof(int), TypeKind.Struct, true)]
    [InlineData(typeof(DayOfWeek), TypeKind.Enum, true)]
    [InlineData(typeof(Action), TypeKind.Delegate, false)]
    [InlineData(typeof(IDisposable), TypeKind.Interface, false)]
    [InlineData(typeof(int[]), TypeKind.Array, false)]
    public void ReflectionShapeDoesNotRequireTypeResolution(Type type, TypeKind kind, bool valueType)
    {
        var symbol = Create(type);
        Assert.Equal(kind, symbol.TypeKind);
        Assert.Equal(valueType, symbol.IsValueType);
        Assert.Equal(!valueType, symbol.IsReferenceType);
        Assert.Same(symbol, symbol.OriginalDefinition);
        Assert.Same(symbol, symbol.ConstructedFrom);
        Assert.Equal(type.Name, symbol.MetadataName);
    }

    [Fact]
    public void SpecialTypeClassificationBelongsToProvider()
    {
        var provider = Provider();
        var reads = 0;
        MetadataSymbolFixture.Set(provider, "GetMetadataSpecialType", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(typeof(int), args![0]);
            reads++;
            return SpecialType.System_Int32;
        }));
        var symbol = Create(typeof(int), provider);
        Assert.Equal(0, reads);
        Assert.Equal(SpecialType.System_Int32, symbol.SpecialType);
        Assert.Equal(1, reads);
    }

    [Fact]
    public void NestedTypeParametersExcludeEnclosingParametersAndAreCached()
    {
        var provider = Provider();
        var parameter = MetadataSymbolFixture.Parameter("TInner", 0);
        var reads = 0;
        MetadataSymbolFixture.Set(provider, "ResolveTypeParameter", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal("TInner", ((Type)args![0]!).Name);
            reads++;
            return parameter;
        }));
        var symbol = Create(typeof(Outer<>.Inner<>), provider);
        Assert.Equal(1, symbol.Arity);
        Assert.Equal("Inner", symbol.Name);
        Assert.Equal(0, reads);
        Assert.Same(parameter, Assert.Single(symbol.TypeParameters));
        Assert.Same(parameter, Assert.Single(symbol.TypeParameters));
        Assert.Equal(1, reads);
    }

    [Fact]
    public void ConstructedTypeUsesProviderDefinition()
    {
        var provider = Provider();
        var definition = MetadataSymbolFixture.Named("Fixture", "Generic");
        MetadataSymbolFixture.Set(provider, "ResolveType", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(typeof(List<>), args![0]);
            return definition;
        }));
        var symbol = Create(typeof(List<int>), provider);
        Assert.Same(definition, symbol.ConstructedFrom);
        Assert.Same(definition, symbol.OriginalDefinition);
    }

    [Fact]
    public void VisitorDispatchAndCompletionRemainAvailable()
    {
        var symbol = Create(typeof(string));
        Assert.Same(symbol, symbol.Accept(new Visitor()));
        Assert.False(symbol.IsCompleted);
        symbol.Complete();
        Assert.True(symbol.IsCompleted);
    }

    [Fact]
    public void TypeAttributeEnumerationRemainsDeferredAndPreservesOrder()
    {
        var type = new AttributeType();
        var attributes = PENamedTypeSymbol.GetCustomAttributesSafe(type);
        Assert.Equal(0, type.Reads);
        Assert.Equal(typeof(AttributeFixture).GetCustomAttributesData().Select(a => a.ToString()), attributes.Select(a => a.ToString()).ToArray());
        Assert.Equal(1, type.Reads);
        _ = attributes.ToArray();
        Assert.Equal(2, type.Reads);
    }

    [Fact]
    public void InvalidTypeAttributeMetadataProducesAnEmptySequence()
    {
        var type = new AttributeType { Failure = new ArgumentException("invalid metadata") };
        var attributes = PENamedTypeSymbol.GetCustomAttributesSafe(type);
        Assert.Equal(0, type.Reads);
        Assert.Empty(attributes);
        Assert.Equal(1, type.Reads);
    }

    [Fact]
    public void UnexpectedTypeAttributeFailuresAreNotSwallowed()
    {
        var failure = new TypeLoadException("missing dependency");
        var type = new AttributeType { Failure = failure };
        var attributes = PENamedTypeSymbol.GetCustomAttributesSafe(type);
        Assert.Same(failure, Assert.Throws<TypeLoadException>(() => attributes.ToArray()));
    }

    [Theory]
    [InlineData("Unrelated.Marker", false, false)]
    [InlineData("Example.TopLevelAttribute", true, false)]
    [InlineData("System.Runtime.CompilerServices.TopLevelAttribute", true, true)]
    public void ContainerClassificationCachesCompleteResultsIndependently(string name, bool language, bool runtime)
    {
        var metadata = new ContainerAttributeType { Attributes = [new NamedAttribute(name)] };
        var symbol = Create(metadata);
        var languageContainer = (INamespaceMemberContainer)symbol;
        var runtimeContainer = (ICliRuntimeNamespaceContainer)symbol;
        Assert.Equal(language, languageContainer.IsNamespaceMemberContainer);
        Assert.Equal(runtime, runtimeContainer.IsRuntimeNamespaceContainer);
        var reads = metadata.Reads;
        Assert.Equal(language, languageContainer.IsNamespaceMemberContainer);
        Assert.Equal(runtime, runtimeContainer.IsRuntimeNamespaceContainer);
        Assert.Equal(reads, metadata.Reads);
    }

    [Fact]
    public void ContainerClassificationRetriesRecoveredAttributeEnumeration()
    {
        var metadata = new ContainerAttributeType { Failure = new ArgumentException("incomplete") };
        var symbol = (INamespaceMemberContainer)Create(metadata);
        Assert.False(symbol.IsNamespaceMemberContainer);
        metadata.Failure = null;
        metadata.Attributes = [new NamedAttribute("Example.TopLevelAttribute")];
        Assert.True(symbol.IsNamespaceMemberContainer);
        Assert.Equal(2, metadata.Reads);
        Assert.True(symbol.IsNamespaceMemberContainer);
        Assert.Equal(2, metadata.Reads);
    }

    [Fact]
    public void ContainerClassificationRetriesUnresolvedAttributeNames()
    {
        var attribute = new NamedAttribute("Example.TopLevelAttribute") { Failure = new TypeLoadException("unresolved") };
        var metadata = new ContainerAttributeType { Attributes = [attribute] };
        var symbol = (INamespaceMemberContainer)Create(metadata);
        Assert.False(symbol.IsNamespaceMemberContainer);
        attribute.Failure = null;
        Assert.True(symbol.IsNamespaceMemberContainer);
        Assert.Equal(2, metadata.Reads);
    }

    [Fact]
    public void PositiveContainerClassificationDoesNotInspectLaterAttributes()
    {
        var failure = new InvalidOperationException("must retain short circuit");
        var metadata = new ContainerAttributeType
        {
            Attributes = [new NamedAttribute("Example.TopLevelAttribute"), new NamedAttribute("Other") { Failure = failure }]
        };
        var symbol = Create(metadata);
        Assert.True(((INamespaceMemberContainer)symbol).IsNamespaceMemberContainer);
        Assert.True(((INamespaceMemberContainer)symbol).IsNamespaceMemberContainer);
        Assert.Equal(1, metadata.Reads);
        Assert.Same(failure, Assert.Throws<InvalidOperationException>(() => ((ICliRuntimeNamespaceContainer)symbol).IsRuntimeNamespaceContainer));
    }

    private sealed class ContainerAttributeType() : TypeDelegator(typeof(AttributeFixture))
    {
        public int Reads { get; private set; }
        public Exception? Failure { get; set; }
        public IList<CustomAttributeData> Attributes { get; set; } = [];

        public override IList<CustomAttributeData> GetCustomAttributesData()
        {
            Reads++;
            if (Failure is not null)
                throw Failure;
            return Attributes;
        }
    }

    private sealed class NamedAttribute(string name) : CustomAttributeData
    {
        private readonly Type _type = new AttributeNameType(name);
        public Exception? Failure { get; set; }
        public override Type AttributeType => Failure is null ? _type : throw Failure;
    }

    private sealed class AttributeNameType(string name) : TypeDelegator(typeof(Attribute))
    {
        public override string? FullName => name;
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ExtensionClassificationPreservesReceiverAndMemberFacts(bool receiver, bool members)
    {
        var type = MetadataSymbolFixture.Make<ExtensionType>(SymbolKind.Type, "Extensions");
        MetadataSymbolFixture.Set(type, "get_ExtensionReceiverType", receiver ? MetadataSymbolFixture.Named("Fixture", "Receiver") : null);
        if (!receiver)
            MetadataSymbolFixture.Set(type, "get_HasMemberLevelExtensions", members);
        Assert.Equal(receiver || members, ExtensionMemberFacts.HasStaticExtensionMembers(type));
    }

    internal interface ExtensionType : NamedTypeSymbol, IExtensionTypeInfo { }

    [Obsolete("metadata fixture")]
    private sealed class AttributeFixture { }

    private sealed class AttributeType() : TypeDelegator(typeof(AttributeFixture))
    {
        public int Reads { get; private set; }
        public Exception? Failure { get; init; }

        public override IList<CustomAttributeData> GetCustomAttributesData()
        {
            Reads++;
            if (Failure is not null)
                throw Failure;
            return typeof(AttributeFixture).GetCustomAttributesData();
        }
    }

    [Theory]
    [InlineData(typeof(int[]), 1)]
    [InlineData(typeof(int[,]), 2)]
    public void ArrayShapeAndElementResolutionRemainLazy(Type runtimeType, int rank)
    {
        var owner = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Fixture");
        var module = MetadataSymbolFixture.Make<ReflectionModuleSymbol>(SymbolKind.Module, "Module");
        MetadataSymbolFixture.Set(owner, "get_ContainingModule", module);
        var element = MetadataSymbolFixture.Named("Int32", "System.Int32");
        var reads = 0;
        MetadataSymbolFixture.Set(module, "GetType", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(typeof(int), args![0]);
            reads++;
            return element;
        }));
        var symbol = new PEArrayTypeSymbol(Provider(), runtimeType.GetTypeInfo(), owner, null, owner, []);
        Assert.Equal(rank, symbol.Rank);
        Assert.False(symbol.IsFixedArray);
        Assert.Null(symbol.FixedLength);
        Assert.Equal(0, reads);
        Assert.Same(element, symbol.ElementType);
        Assert.Same(element, symbol.ElementType);
        Assert.Equal(1, reads);
    }

    [Fact]
    public void NamedFieldLookupReusesImportedSymbols()
    {
        var provider = Provider();
        MetadataSymbolFixture.Set(provider, "GetMetadataSpecialType", SpecialType.None);
        var symbol = Create(typeof(MemberFixture), provider);
        var field = Assert.IsAssignableFrom<FieldSymbol>(Assert.Single(symbol.GetMembers(nameof(MemberFixture.Value))));
        Assert.Same(symbol, field.ContainingType);
        Assert.Same(field, Assert.Single(symbol.GetMembers(nameof(MemberFixture.Value))));
        Assert.Equal(nameof(MemberFixture.Value), field.Name);
    }

    private sealed class MemberFixture
    {
        public int Value;
    }

    [Fact]
    public void UnionCaseKeepsSemanticAndMetadataOwnersDistinct()
    {
        var owner = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Fixture");
        var union = new PEUnionSymbol(Provider(), typeof(MemberFixture).GetTypeInfo(), owner, null, owner, []);
        var metadataOwner = MetadataSymbolFixture.Named("Companion", "Fixture.Companion");
        var variant = new PEUnionCaseSymbol(Provider(), typeof(MemberFixtureCase).GetTypeInfo(), union, metadataOwner, owner, [], union);
        Assert.True(union.IsUnion);
        Assert.Same(union, variant.Union);
        Assert.Same(union, variant.ContainingType);
        Assert.Same(metadataOwner, variant.MetadataContainingType);
        Assert.Equal("Case", variant.Name);
        Assert.Equal("Case", variant.Name);
        Assert.Equal(nameof(MemberFixtureCase), variant.MetadataName);
    }

    private sealed class MemberFixtureCase { }

    private static ReflectionNamedTypeProvider Provider() => MetadataSymbolFixture.Make<ReflectionNamedTypeProvider>(SymbolKind.Type, "Provider");

    private static PENamedTypeSymbol Create(Type type, ReflectionNamedTypeProvider? provider = null)
    {
        var owner = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Fixture");
        MetadataSymbolFixture.Set(owner, "get_ContainingModule", MetadataSymbolFixture.Make<ReflectionModuleSymbol>(SymbolKind.Module, "Module"));
        return new PENamedTypeSymbol(provider ?? Provider(), type.GetTypeInfo(), owner, null, owner, [], addAsMember: false);
    }

    private sealed class Visitor : SymbolVisitor<NamedTypeSymbol>
    {
        public override NamedTypeSymbol VisitNamedType(NamedTypeSymbol symbol) => symbol;
    }

    public sealed class Outer<TOuter>
    {
        public sealed class Inner<TInner> { }
    }
}
