using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class OperatorCandidateLookupTests
{
    private const string Name = "op_Addition";

    [Fact]
    public void EmptyLookupSkipsAccessibilityAndRejectsInterfaceMembersOnConcreteTypes()
    {
        var owner = Container("Number");
        var operand = Operand("Number", owner, Method(owner, false), Method(owner, kind: MethodKind.Ordinary),
            Method(Container("IAdd", TypeKind.Interface)));
        var services = new Services();

        Assert.Empty(OperatorCandidateLookup.Find(services, Name, operand, operand, null));
        Assert.Equal(0, services.AccessChecks);
        Assert.Same(operand, Assert.Single(services.Operands));
    }

    [Fact]
    public void ConstrainedLookupAcceptsStaticInterfaceOperatorsOnce()
    {
        var operand = Parameter("T", 0);
        var owner = Container("IAdd", TypeKind.Interface);
        var method = Method(owner);
        var services = new Services { Constraints = [Method(owner, false), method, method] };

        var result = OperatorCandidateLookup.Find(services, Name, operand, operand, null);
        Assert.Same(method, Assert.Single(result));
        Assert.Equal(1, services.AccessChecks);
        Assert.Same(operand, Assert.Single(services.Operands));
    }

    [Fact]
    public void DeclaredAndExtensionCandidatesKeepOrderAndDeduplicateEquivalentSymbols()
    {
        var owner = Container("Left");
        var first = Method(owner);
        var last = Method(Container("Right"));
        var left = Operand("Left", first);
        var right = Operand("Right", Method(owner), last);
        var container = Container("Operators");
        container.MarkAsExtensionContainer();
        container.SetExtensionReceiverType(left);
        var extension = Method(container);
        var services = new Services { ExtensionMethods = [extension] };

        var result = OperatorCandidateLookup.Find(services, Name, left, right, Location.None);
        Assert.Collection(result, m => Assert.Same(first, m), m => Assert.Same(extension, m), m => Assert.Same(last, m));
        Assert.Collection(services.Operands, t => Assert.Same(left, t), t => Assert.Same(right, t));
        Assert.Equal(1, services.AccessChecks);
        Assert.Same(Location.None, services.Location);
    }

    private static SourceNamedTypeSymbol Container(string name, TypeKind kind = TypeKind.Class) =>
        new(name, null, kind, Make<AssemblySymbol>(SymbolKind.Assembly, "Source"), null, null, [], [], addAsMember: false);

    private static MethodSymbol Method(NamedTypeSymbol owner, bool isStatic = true, MethodKind kind = MethodKind.UserDefinedOperator) =>
        new SourceMethodSymbol(Name, owner, [], owner, owner, null, [], [], isStatic, kind);

    private static NamedTypeSymbol Operand(string name, params Symbol[] members)
    {
        var operand = Make<NamedTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(operand, "GetMembers", members.ToImmutableArray());
        ((IdentityProxy)(object)operand).ReadOnce.Add("GetMembers");
        return operand;
    }

    private sealed class Services : OperatorCandidateServices
    {
        internal MethodSymbol[] Constraints { get; init; } = [];
        internal MethodSymbol[] ExtensionMethods { get; init; } = [];
        internal List<TypeSymbol> Operands { get; } = [];
        internal int AccessChecks { get; private set; }
        internal Location? Location { get; private set; }

        public IEnumerable<MethodSymbol> Constrained(string name, TypeParameterSymbol operand)
        {
            Assert.Equal(Name, name);
            return Constraints;
        }

        public IEnumerable<MethodSymbol> Extensions(string name, TypeSymbol operand)
        {
            Assert.Equal(Name, name);
            Operands.Add(operand);
            return ExtensionMethods;
        }

        public ImmutableArray<MethodSymbol> Accessible(ImmutableArray<MethodSymbol> methods, Location? location)
        {
            AccessChecks++;
            Location = location;
            return methods;
        }
    }
}
