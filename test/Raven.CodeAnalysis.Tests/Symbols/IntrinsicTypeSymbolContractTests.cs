using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class IntrinsicTypeSymbolContractTests
{
    [Fact]
    public void NullTypeUsesTheServicesObjectAndItsInterfaces()
    {
        var services = new Services();
        var direct = Make<NamedTypeSymbol>(SymbolKind.Type, "Direct");
        var inherited = Make<NamedTypeSymbol>(SymbolKind.Type, "Inherited");
        Set(services.Object, "get_Interfaces", ImmutableArray.Create(direct));
        Set(services.Object, "get_AllInterfaces", ImmutableArray.Create(direct, inherited));
        var type = new NullTypeSymbol(services);
        Assert.Equal("null", type.Name);
        Assert.Equal(TypeKind.Null, type.TypeKind);
        Assert.Equal(SpecialType.None, type.SpecialType);
        Assert.Same(services.Assembly, type.ContainingSymbol);
        Assert.Same(services.Namespace, type.ContainingNamespace);
        Assert.Same(services.Object, type.BaseType);
        Assert.Same(direct, Assert.Single(type.Interfaces));
        Assert.Equal(new[] { direct, inherited }, type.AllInterfaces);
        Assert.Null(type.OriginalDefinition);
        Assert.Empty(type.GetMembers());
        Assert.Empty(type.GetMembers("missing"));
        Assert.Null(type.LookupType("missing"));
        Assert.False(type.IsMemberDefined("missing", out var member));
        Assert.Null(member);
        Assert.Same(type, type.Accept(new IdentityVisitor()));
        Assert.Same(type, Assert.Single(services.Members));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void UnitContractControlsNamingAndNamespaceRegistration(bool configured)
    {
        var services = new Services();
        if (configured) services.RuntimeUnitContract = new("Runtime", "Language.Values.UnitValue");
        var type = new UnitTypeSymbol(services, services.Namespace);
        Assert.Equal(configured ? "UnitValue" : "Unit", type.Name);
        Assert.Equal(TypeKind.Unit, type.TypeKind);
        Assert.Equal(SpecialType.System_Unit, type.SpecialType);
        Assert.True(type.IsValueType);
        Assert.True(type.IsClosed);
        Assert.False(type.IsGenericType);
        Assert.Same(services.ValueType, type.BaseType);
        Assert.Same(type, type.OriginalDefinition);
        Assert.Same(type, type.ConstructedFrom);
        Assert.Same(type, type.Construct(type));
        Assert.Same(type, type.Accept(new IdentityVisitor()));
        Assert.Empty(type.GetMembers());
        Assert.Empty(type.Interfaces);
        Assert.Empty(type.AllInterfaces);
        Assert.Equal(configured ? 0 : 1, services.Members.Count);
        Assert.Null(((IUnitTypeIdentity)type).RuntimeRepresentation);
        Assert.Equal(1, services.ResolveCount);
        services.Resolved = services.ValueType;
        Assert.Same(services.ValueType, ((IUnitTypeIdentity)type).RuntimeRepresentation);
        Assert.Equal(2, services.ResolveCount);
    }

    [Fact]
    public void ExplicitUnitRepresentationAvoidsLazyResolution()
    {
        var services = new Services();
        var type = new UnitTypeSymbol(services, services.Namespace, services.ValueType);
        Assert.Same(services.ValueType, ((IUnitTypeIdentity)type).RuntimeRepresentation);
        Assert.Equal(0, services.ResolveCount);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnitSelectionUsesEligibleSourceOrFirstMatchingReference(bool allowSource)
    {
        var contract = new RuntimeUnitContract("Owner", "System.Void");
        var source = Make<AssemblySymbol>(SymbolKind.Assembly, "Owner");
        var reference = Make<AssemblySymbol>(SymbolKind.Assembly, "Owner");
        var other = Make<AssemblySymbol>(SymbolKind.Assembly, "owner");
        var selected = Make<NamedTypeSymbol>(SymbolKind.Type, "Void");
        var expected = allowSource ? source : reference;
        Set(selected, "get_ContainingAssembly", expected);
        Set(expected, "GetTypeByMetadataName", new Func<object?[]?, object?>(args =>
        {
            Assert.Equal(contract.TypeName, args![0]);
            return selected;
        }));

        Assert.Same(selected, Compilation.SelectRuntimeUnitType(contract, allowSource ? source : null, [other, reference, source]));
        Assert.Null(Compilation.SelectRuntimeUnitType(contract, other, [other]));
    }

    [Fact]
    public void UnitSelectionRejectsSourceLookupFallbackToAnotherOwner()
    {
        var source = Make<AssemblySymbol>(SymbolKind.Assembly, "Owner");
        var fallback = Make<NamedTypeSymbol>(SymbolKind.Type, "Void");
        Set(fallback, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Bootstrap"));
        Set(source, "GetTypeByMetadataName", fallback);
        Assert.Null(Compilation.SelectRuntimeUnitType(new RuntimeUnitContract("Owner", "System.Void"), source, []));
    }

    private sealed class IdentityVisitor : SymbolVisitor<Symbol>
    {
        public override Symbol DefaultVisit(Symbol symbol) => symbol;
    }

    internal interface MemberNamespace : NamespaceSymbol, SymbolMemberContainer { }

    private sealed class Services : IntrinsicTypeServices
    {
        public AssemblySymbol Assembly { get; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Owner");
        public MemberNamespace Namespace { get; } = Make<MemberNamespace>(SymbolKind.Namespace, "System");
        public NamedTypeSymbol Object { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "Object");
        public NamedTypeSymbol ValueType { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "ValueType");
        public RuntimeUnitContract? RuntimeUnitContract { get; set; }
        public NamedTypeSymbol? Resolved { get; set; }
        public int ResolveCount { get; private set; }
        public List<Symbol> Members { get; } = [];

        public Services()
        {
            Set(Assembly, "get_GlobalNamespace", Namespace);
            Set(Namespace, "AddMember", new Func<object?[]?, object?>(args => { Members.Add((Symbol)args![0]!); return null; }));
        }

        public NamedTypeSymbol GetSpecialType(SpecialType type) => type switch
        {
            SpecialType.System_Object => Object,
            SpecialType.System_ValueType => ValueType,
            _ => throw new InvalidOperationException(type.ToString())
        };

        public NamedTypeSymbol? ResolveRuntimeUnitType()
        {
            ResolveCount++;
            return Resolved;
        }
    }
}
