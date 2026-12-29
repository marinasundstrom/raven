using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Binding;

[Trait("Target", "Shared")]
public sealed class BlockSymbolQueryTests
{
    [Fact]
    public void RebindingLocal_RejectsRecursiveLookupButAllowsRetryAfterCancellation()
    {
        var tree = SyntaxTree.ParseText("func Main() { let value = 42 }");
        var compilation = Compilation.Create("rebind", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var declaration = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var parent = compilation.GetSemanticModel(tree).GetBinder(declaration);
        var binder = new RebindingProbe(parent, declaration);
        IdentifierServices services = binder;

        Assert.Throws<OperationCanceledException>(() => services.RebindLocal(declaration));
        var local = Assert.IsAssignableFrom<LocalSymbol>(services.RebindLocal(declaration));
        Assert.Equal("value", local.Name);
        Assert.Equal(SpecialType.System_Int32, local.Type.SpecialType);
        Assert.Equal(2, binder.Attempts);
    }

    private sealed class RebindingProbe(Binder parent, VariableDeclaratorSyntax declaration)
        : BlockBinder(parent.ContainingSymbol!, parent)
    {
        public int Attempts { get; private set; }

        protected override BoundExpression BindLocalValue(ExpressionSyntax syntax, TypeSymbol? target)
        {
            if (++Attempts == 1)
            {
                Assert.Null(((IdentifierServices)this).RebindLocal(declaration));
                throw new OperationCanceledException();
            }

            return base.BindLocalValue(syntax, target);
        }
    }
}
