using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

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
        Assert.True(LinearConstructorCall.TryResolve(method, null, out var call, out var failure), failure);
        Assert.True(call.IsSelf);
        Assert.Equal(defaultValueConstructor, call.ZeroesStorage);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void SelfDelegationValidatesTheArgumentCount(bool valid)
    {
        var owner = Owner();
        var method = Method(owner);
        var target = Method(owner);
        var argument = new BoundDefaultValueExpression(owner);
        if (valid)
            target.SetParameters([new SourceParameterSymbol("value", owner, target, owner, null, [], [])]);
        method.SetConstructorInitializer(new BoundObjectCreationExpression(target, [argument]));

        Assert.Equal(valid, LinearConstructorCall.TryResolve(method, null, out var call, out var failure));
        if (valid)
        {
            Assert.Null(failure);
            Assert.True(call.IsSelf);
            Assert.Same(target, call.Target);
            Assert.Same(argument, Assert.Single(call.Arguments));
        }
        else
        {
            Assert.Null(call.Target);
            Assert.Equal("self constructor argument shape", failure);
        }
    }

    [Theory]
    [InlineData(0, true, "direct base constructor unavailable")]
    [InlineData(1, true, null)]
    [InlineData(2, true, "direct base constructor unavailable")]
    [InlineData(1, false, "class base initialization")]
    public void ImplicitBaseCallRequiresOneSupportedTarget(int count, bool enabled, string? expectedFailure)
    {
        var owner = Owner();
        var parent = Named("Fixture", "Parent");
        Set(owner, "get_IsReferenceType", true);
        Set(owner, "get_BaseType", parent);
        var candidates = Enumerable.Range(0, count).Select(_ => Method(parent)).ToImmutableArray<Symbol>();
        Set(parent, "GetMembers", candidates);
        var capabilities = new EmissionCapabilities([], [], allowsLocalClassInheritance: enabled);

        Assert.Equal(expectedFailure is null,
            LinearConstructorCall.TryResolve(Method(owner), capabilities, out var call, out var failure));
        Assert.Equal(expectedFailure, failure);
        if (expectedFailure is null)
        {
            Assert.Same(Assert.Single(candidates), call.Target);
            Assert.False(call.IsSelf);
            Assert.Empty(call.Arguments);
        }
        else
            Assert.Null(call.Target);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RecordCopyConstructorForwardsTheSourceToTheParentCopyConstructor(bool includeByRefOverload)
    {
        var root = Make<Symbol>(SymbolKind.Namespace, "Root");
        var parent = new SourceNamedTypeSymbol("Parent", null, TypeKind.Class, root, null, null, [], []);
        var owner = new SourceNamedTypeSymbol("Child", parent, TypeKind.Class, root, null, null, [], []);
        parent.RegisterRecordModifier(true);
        owner.RegisterRecordModifier(true);
        if (includeByRefOverload)
        {
            var byRef = Method(parent);
            byRef.SetParameters([new SourceParameterSymbol("other", parent, byRef, parent, null, [], [], RefKind.Ref)]);
        }

        var target = Method(parent);
        target.SetParameters([new SourceParameterSymbol("other", parent, target, parent, null, [], [])]);
        var source = Method(owner);
        var parameter = new SourceParameterSymbol("other", owner, source, owner, null, [], []);
        source.SetParameters([parameter]);
        var capabilities = new EmissionCapabilities([], [], allowsLocalClassInheritance: true);

        Assert.True(LinearConstructorCall.TryResolve(source, capabilities, out var call, out var failure), failure);
        Assert.Same(target, call.Target);
        Assert.False(call.IsSelf);
        Assert.Same(parameter, Assert.IsType<BoundParameterAccess>(Assert.Single(call.Arguments)).Parameter);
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

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ClassEvaluatesBeforeBaseAndDefersOnlyStoresWhenRequired(bool deferStores)
    {
        var owner = Owner();
        Set(owner, "get_IsReferenceType", true);
        var constructor = Method(owner);
        var value = new BoundDefaultValueExpression(owner);
        var field = Field(owner, "Value", false, value);
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(field));
        var syntax = SyntaxTree.ParseText("class Owner {}").GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        Assert.True(LinearBodyInitialization.IsDeclarationConstructor(constructor, syntax));

        var plan = LinearBodyInitialization.Create(constructor, syntax, owner, deferStores);
        var evaluation = Assert.Single(plan.BeforeBase!.Statements);
        if (deferStores)
        {
            var local = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(evaluation).Declarators);
            Assert.Same(value, local.Initializer);
            var store = Assert.IsType<BoundAssignmentStatement>(Assert.Single(plan.AfterBase!.Statements));
            var assignment = Assert.IsType<BoundFieldAssignmentExpression>(store.Expression);
            Assert.Same(field, assignment.Field);
            Assert.Same(local.Local, Assert.IsType<BoundLocalAccess>(assignment.Right).Local);
        }
        else
        {
            Assert.Null(plan.AfterBase);
            Assert.Same(value, Assert.IsType<BoundAssignmentStatement>(evaluation).Expression.Right);
        }
    }

    [Fact]
    public void ValueConstructorClearsInstanceStorageBeforeDeclaredInitializers()
    {
        var owner = Owner();
        Set(owner, "get_IsReferenceType", false);
        var constructor = Method(owner);
        var value = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, owner);
        var first = Field(owner, "First", false, value);
        var other = Field(owner, "Other", true, value);
        var last = Field(owner, "Last", false, null);
        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(first, other, last));
        var syntax = SyntaxTree.ParseText("struct Owner {}").GetRoot().DescendantNodes().OfType<StructDeclarationSyntax>().Single();
        Assert.True(LinearBodyInitialization.IsDeclarationConstructor(constructor, syntax));

        var plan = LinearBodyInitialization.Create(constructor, syntax, owner, true);
        Assert.Null(plan.BeforeBase);
        var assignments = plan.AfterBase!.Statements.Cast<BoundAssignmentStatement>()
            .Select(statement => Assert.IsType<BoundFieldAssignmentExpression>(statement.Expression)).ToArray();
        Assert.Equal([first, last, first], assignments.Select(a => a.Field));
        Assert.IsType<BoundDefaultValueExpression>(assignments[0].Right);
        Assert.IsType<BoundDefaultValueExpression>(assignments[1].Right);
        Assert.Same(value, assignments[2].Right);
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
