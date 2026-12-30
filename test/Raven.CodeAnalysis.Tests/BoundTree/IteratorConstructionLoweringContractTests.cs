using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IteratorConstructionLoweringContractTests
{
    private sealed class Services(StateMachineServices symbols) : TypeInferenceMatchingServices
    {
        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => symbols.GetSpecialType(specialType);

        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) =>
            new(isImplicit: true, isReference: true);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ConstructionBindsCapturesAndConstructorToTheSameMachine(bool generic, bool instance)
    {
        var symbols = StateMachinePortContractTests.Services(false);
        var result = symbols.GetSpecialType(SpecialType.System_Object);
        var method = new SourceMethodSymbol("Values", result, [], Make<Symbol>(SymbolKind.Namespace, "Root"),
            null, null, [], [], isStatic: !instance, isAsync: true);
        TypeSymbol element = result;
        if (generic)
        {
            var parameter = new SourceTypeParameterSymbol("T", method, null, null, [], [], 0,
                TypeParameterConstraintKind.None, [], VarianceKind.None);
            method.SetTypeParameters([parameter]);
            element = parameter;
        }

        var first = new SourceParameterSymbol("state", element, method, null, null, [], []);
        var second = new SourceParameterSymbol("current", result, method, null, null, [], []);
        method.SetParameters([first, second]);
        var machine = new SynthesizedIteratorTypeSymbol(symbols, method, "Iterator",
            IteratorMethodKind.AsyncEnumerator, element, result);
        var body = IteratorConstructionLowering.Rewrite(new Services(symbols), method, machine);
        var declaration = Assert.IsType<BoundLocalDeclarationStatement>(body.Statements.First());
        var variable = Assert.Single(declaration.Declarators);
        var creation = Assert.IsType<BoundObjectCreationExpression>(variable.Initializer);
        var owner = variable.Local.Type;
        Assert.Same(owner, creation.Constructor.ContainingType);
        Assert.Equal(generic, owner is ConstructedNamedTypeSymbol);
        var captures = body.Statements.OfType<BoundAssignmentStatement>()
            .Select(statement => Assert.IsType<BoundFieldAssignmentExpression>(statement.Expression)).ToArray();
        Assert.Equal(instance ? 4 : 3, captures.Length);
        Assert.All(captures, capture =>
        {
            Assert.Same(owner, capture.Field.ContainingType);
            Assert.Same(variable.Local, Assert.IsType<BoundLocalAccess>(capture.Receiver).Local);
        });
        if (instance)
            Assert.IsType<BoundSelfExpression>(captures[0].Right);
        Assert.Same(first, Assert.IsType<BoundParameterAccess>(captures[^3].Right).Parameter);
        Assert.Same(element, captures[^3].Field.Type);
        Assert.Same(second, Assert.IsType<BoundParameterAccess>(captures[^2].Right).Parameter);
        Assert.Equal(machine.StateField.Name, captures[^1].Field.Name);
        Assert.Equal(0, Assert.IsType<BoundLiteralExpression>(captures[^1].Right).Value);
        Assert.Same(result, Assert.IsType<BoundReturnStatement>(body.Statements.Last()).Expression!.Type);
    }
}
