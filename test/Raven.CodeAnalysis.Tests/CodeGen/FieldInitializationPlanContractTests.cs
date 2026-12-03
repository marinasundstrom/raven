using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class FieldInitializationPlanContractTests
{
    [Theory]
    [InlineData(true, false, MethodKind.Constructor, true)]
    [InlineData(false, false, MethodKind.Constructor, false)]
    [InlineData(true, true, MethodKind.StaticConstructor, false)]
    [InlineData(true, false, MethodKind.Ordinary, false)]
    public void BeforeBasePolicyUsesMethodAndOwnerKind(bool referenceType, bool isStatic, MethodKind kind, bool expected)
    {
        var owner = Owner();
        Set(owner, "get_IsReferenceType", referenceType);
        var method = new SourceMethodSymbol("M", owner, [], owner, owner, null, [], [], isStatic: isStatic, methodKind: kind);
        Assert.Equal(expected, FieldInitializationPlan.RunsBeforeBaseConstructor(method));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void CanonicalOrderAndInitializerIdentityArePreserved(bool isStatic)
    {
        var owner = Owner();
        var method = Method(owner, isStatic);
        var unit = Named("Core", "Unit");
        var firstValue = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 1, owner);
        var secondValue = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 2, owner);
        var first = Field(owner, "First", isStatic, firstValue);
        var excluded = Field(owner, "OtherStorage", !isStatic, firstValue);
        var absent = Field(owner, "Absent", isStatic, null);
        var second = Field(owner, "Second", isStatic, secondValue);
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(first, excluded, absent, second));
        var assignments = FieldInitializationPlan.Create(method, unit).Select(s => Assert.IsType<BoundFieldAssignmentExpression>(s.Expression)).ToArray();
        Assert.Equal(new[] { first, second }, assignments.Select(a => a.Field));
        Assert.Same(firstValue, assignments[0].Right);
        Assert.Same(secondValue, assignments[1].Right);
        Assert.All(assignments, assignment =>
        {
            Assert.Same(unit, assignment.UnitType);
            if (isStatic) Assert.Null(assignment.Receiver);
            else Assert.Same(owner, Assert.IsType<BoundSelfExpression>(assignment.Receiver).Type);
        });
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ParameterInitializersOnlyBelongToTheirConstructor(bool ownsParameter)
    {
        var owner = Owner();
        var method = Method(owner);
        var other = Method(owner);
        var parameter = new SourceParameterSymbol("value", owner, other, owner, null, [], []);
        method.SetParameters(ownsParameter ? [parameter] : []);
        var initializer = new BoundParameterAccess(parameter);
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(Field(owner, "Value", false, initializer)));
        var plan = FieldInitializationPlan.Create(method, owner).ToArray();
        Assert.Equal(ownsParameter ? 1 : 0, plan.Length);
        if (ownsParameter) Assert.Same(initializer, plan[0].Expression.Right);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void SelfDelegationSkipsInitializationExceptForZeroValueConstruction(bool defaultValueConstructor)
    {
        var owner = Owner();
        var method = Method(owner);
        var services = Make<IntrinsicTypeServices>(SymbolKind.Namespace, "Services");
        MethodSymbol target = defaultValueConstructor ? new SynthesizedDefaultValueTypeConstructorSymbol(owner, services) : Method(owner);
        method.SetConstructorInitializer(new BoundObjectCreationExpression(target, []));
        var initializer = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 3, owner);
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(Field(owner, "Value", false, initializer)));
        var plan = FieldInitializationPlan.Create(method, owner).ToArray();
        Assert.Equal(defaultValueConstructor ? 1 : 0, plan.Length);
    }

    [Fact]
    public void InitializersAreObservedAtEnumerationTime()
    {
        var owner = Owner();
        var method = Method(owner);
        var field = Field(owner, "Value", false, null);
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(field));
        var plan = FieldInitializationPlan.Create(method, owner);
        Assert.Empty(plan);
        var initializer = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 4, owner);
        field.SetInitializer(initializer);
        Assert.Same(initializer, Assert.Single(plan).Expression.Right);
        field.SetInitializer(null);
        Assert.Empty(plan);
    }

    private static NamedTypeSymbol Owner()
    {
        var owner = Named("Fixture", "Owner");
        Set(owner, "get_Locations", ImmutableArray<Location>.Empty);
        return owner;
    }

    private static SourceMethodSymbol Method(NamedTypeSymbol owner, bool isStatic = false)
        => new(".ctor", owner, [], owner, owner, null, [], [], isStatic: isStatic, methodKind: MethodKind.Constructor);

    private static SourceFieldSymbol Field(NamedTypeSymbol owner, string name, bool isStatic, BoundExpression? initializer)
        => new(name, owner, isStatic, false, false, null, owner, owner, null, [], [], initializer);
}
