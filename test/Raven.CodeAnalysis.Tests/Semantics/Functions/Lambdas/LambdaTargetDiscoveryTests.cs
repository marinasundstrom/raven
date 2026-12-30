using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class LambdaTargetDiscoveryTests : CompilationTestBase
{
    private sealed class Services(MethodSymbol method) : LambdaTargetServices
    {
        public int Lookups { get; private set; }

        public NamedTypeSymbol? NominalTarget(NamedTypeSymbol type) => null;

        public ImmutableArray<MethodSymbol> LookupAccessible(IdentifierNameSyntax identifier)
        {
            Lookups++;
            return [method];
        }

        public BoundExpression ProbeMember(ExpressionSyntax expression)
        {
            Lookups++;
            return new BoundMethodGroupExpression(null, [method], method.ReturnType);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("Pick")]
    [InlineData("Projector.Pick")]
    public void DiscoveryReusesTargetsOnlyWithinTheSameTreeAndSpan(string callee)
    {
        var (compilation, _) = CreateCompilation("""
            import System.*
            class Projector {
                static func Pick(value: int, callback: Func<int, int>) -> int => callback(value)
            }
            """);
        var method = Assert.IsAssignableFrom<MethodSymbol>(Assert.Single(compilation.GetTypeByMetadataName("Projector")!.GetMembers("Pick")));
        var services = new Services(method);
        var targets = new LambdaTargets(services);
        var source = $"{callee}(1, x => x)\n{callee}(1, x => x)";
        var tree = SyntaxTree.ParseText(source);
        var lambdas = tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().ToArray();
        Assert.Equal(2, lambdas.Length);

        void Check(FunctionExpressionSyntax lambda) =>
            Assert.Same(method.Parameters[1].Type, Assert.Single(targets.Candidates(lambda)));

        Check(lambdas[0]);
        Check(lambdas[0]);
        Assert.Equal(1, services.Lookups);
        Check(lambdas[1]);
        Check(SyntaxTree.ParseText(source).GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().First());
        Assert.Equal(3, services.Lookups);

        targets.Record(lambdas[0], [method], 1, false, null, false, null);
        Check(lambdas[0]);
        Assert.Equal(3, services.Lookups);
        targets.Set(lambdas[0], []);
        Check(lambdas[0]);
        Assert.Equal(4, services.Lookups);
    }
}
