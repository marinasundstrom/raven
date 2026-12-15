using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class DeferredFieldStoresTests
{
    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(3)]
    public void EachInitializerHasItsOwnConstructorLocalAndRetainsItsField(int count)
    {
        var owner = new SourceNamedTypeSymbol("Owner", null, TypeKind.Class,
            Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], [], addAsMember: false);
        var constructor = new SourceMethodSymbol(".ctor", owner, [], owner, owner, null, [], [],
            isStatic: false, methodKind: MethodKind.Constructor);
        var receiver = new BoundSelfExpression(owner);
        var inputs = Enumerable.Range(0, count).Select(i =>
        {
            var field = new SourceFieldSymbol("Value" + i, owner, false, false, false, null, owner, owner, null, [], [], null);
            return new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
                receiver, field, new BoundDefaultValueExpression(owner), owner));
        }).ToArray();

        var deferred = DeferredFieldStores.Create(constructor, inputs);
        var values = deferred.Evaluation.Statements.OfType<BoundLocalDeclarationStatement>()
            .SelectMany(statement => statement.Declarators).ToArray();
        var stores = deferred.Stores.Statements.OfType<BoundAssignmentStatement>()
            .Select(statement => Assert.IsType<BoundFieldAssignmentExpression>(statement.Expression)).ToArray();
        Assert.Equal(count, values.Select(value => value.Local).Distinct(ReferenceEqualityComparer.Instance).Count());
        Assert.Equal(count, values.Length);
        Assert.Equal(count, stores.Length);
        for (var i = 0; i < count; i++)
        {
            var input = Assert.IsType<BoundFieldAssignmentExpression>(inputs[i].Expression);
            Assert.Same(input.Right, values[i].Initializer);
            Assert.Same(constructor, values[i].Local.ContainingSymbol);
            Assert.Same(input.Field.Type, values[i].Local.Type);
            Assert.Same(input.Field, stores[i].Field);
            Assert.Same(receiver, stores[i].Receiver);
            Assert.Same(values[i].Local, Assert.IsType<BoundLocalAccess>(stores[i].Right).Local);
        }
    }
}
