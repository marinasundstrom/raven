using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class SourceUnionPlanContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ParenthesizedAlternativesDoNotInventACompanion(bool generic)
    {
        var union = Create(generic);
        union.SetMemberTypes([Named("Test", "Alternative")]);
        var plan = SourceUnionDeclarationPlan.Create(union);
        Assert.Same(union, plan.Union);
        Assert.Same(union, Assert.Single(plan.Types).Symbol);
        Assert.Null(union.CompanionType);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PhysicalCompanionPrecedesCasesAndCarrierMembersDoNotDuplicateThem(bool generic)
    {
        var union = Create(generic);
        var first = Case(union, "First", 0);
        var second = Case(union, "Second", 1);
        union.SetCases([first, second]);
        var plan = SourceUnionDeclarationPlan.Create(union);
        var expected = generic
            ? new NamedTypeSymbol[] { union, union.GetMetadataCaseContainer(), first, second }
            : new NamedTypeSymbol[] { union, first, second };
        Assert.Equal(expected, plan.Types.Select(t => t.Symbol));
        Assert.Same(union.GetMetadataCaseContainer(), plan.Types.Single(t => ReferenceEquals(t.Symbol, first)).MetadataOwner);
        Assert.Same(union.GetMetadataCaseContainer(), plan.Types.Single(t => ReferenceEquals(t.Symbol, second)).MetadataOwner);
    }

    [Fact]
    public void UncalledMethodsAndPropertyAccessorsAppearOnceInDeclarationOrder()
    {
        var union = Create(false);
        var ordinary = Method(union, "Uncalled");
        var getter = Method(union, "get_Value", MethodKind.PropertyGet);
        var setter = Method(union, "set_Value", MethodKind.PropertySet);
        var property = new SourcePropertySymbol("Value", union, union, union, union.ContainingNamespace, [], []);
        property.SetAccessors(getter, setter);
        var field = new SourceFieldSymbol("value", union, false, false, false, null, union, union, union.ContainingNamespace, [], []);
        var type = Assert.Single(SourceUnionDeclarationPlan.Create(union).Types);
        Assert.Equal(new MethodSymbol[] { ordinary, getter, setter }, type.Methods);
        Assert.Same(property, Assert.Single(type.Properties));
        Assert.Same(field, Assert.Single(type.Fields));
    }

    [Fact]
    public void NestedTypesAreTraversedAndForeignMembersAreExcluded()
    {
        var union = Create(false);
        var nested = new SourceNamedTypeSymbol("Nested", null, TypeKind.Class, union, union, union.ContainingNamespace, [], []);
        var method = Method(nested, "NestedMethod");
        union.AddMember(method); // Enumerated here, but owned by the nested type.
        var plan = SourceUnionDeclarationPlan.Create(union);
        Assert.Equal(new NamedTypeSymbol[] { union, nested }, plan.Types.Select(t => t.Symbol));
        Assert.DoesNotContain(method, plan.Types[0].Members);
        Assert.DoesNotContain(method, plan.Types[0].Methods);
        Assert.Same(method, Assert.Single(plan.Types[1].Methods));
        Assert.Same(union, plan.Types[1].MetadataOwner);
    }

    [Fact]
    public void APlanRetainsItsMemberSnapshot()
    {
        var union = Create(false);
        var initial = SourceUnionDeclarationPlan.Create(union);
        var method = Method(union, "AddedLater");
        var later = SourceUnionDeclarationPlan.Create(union);
        Assert.Empty(Assert.Single(initial.Types).Methods);
        Assert.Same(method, Assert.Single(Assert.Single(later.Types).Methods));
        var copy = later with { Types = initial.Types };
        Assert.Same(union, copy.Union);
        Assert.Equal(initial.Types, copy.Types);
        Assert.Equal(initial, copy);
    }

    [Fact]
    public void MissingAccessorsDoNotAbortDiscoveryOfLaterMethods()
    {
        var union = Create(false);
        var property = new SourcePropertySymbol("Empty", union, union, union, union.ContainingNamespace, [], []);
        var method = Method(union, "Later");
        var declaration = Assert.Single(SourceUnionDeclarationPlan.Create(union).Types);
        Assert.Same(property, Assert.Single(declaration.Properties));
        Assert.Same(method, Assert.Single(declaration.Methods));
    }

    [Fact]
    public void RepeatedCaseSymbolsHaveOnePhysicalDeclaration()
    {
        var union = Create(false);
        var value = Case(union, "Value", 0);
        union.SetCases([value, value]);
        Assert.Equal(2, union.DeclaredCaseTypes.Length);
        var plan = SourceUnionDeclarationPlan.Create(union);
        Assert.Equal(new NamedTypeSymbol[] { union, value }, plan.Types.Select(t => t.Symbol));
    }

    private static SourceMethodSymbol Method(SourceNamedTypeSymbol owner, string name, MethodKind kind = MethodKind.Ordinary)
        => new(name, owner, [], owner, owner, owner.ContainingNamespace, [], [], methodKind: kind);

    private static SourceUnionCaseTypeSymbol Case(SourceUnionSymbol union, string name, int ordinal)
        => new(name, ordinal, union, union.GetMetadataCaseContainer(), union, TypeKind.Struct, union, union, union.ContainingNamespace, [], [], Accessibility.Public);

    private static SourceUnionSymbol Create(bool generic)
    {
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Test");
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        Set(ns, "get_ContainingSymbol", assembly);
        Set(ns, "get_ContainingAssembly", assembly);
        Set(assembly, "GetTypeByMetadataName", Named("Test", "System.Object"));
        var union = new SourceUnionSymbol("Result", Named("Test", "System.ValueType"), TypeKind.Struct, ns, null, ns, [], [], Accessibility.Public);
        if (generic) union.SetTypeParameters([Parameter("T", 0)]);
        return union;
    }
}
