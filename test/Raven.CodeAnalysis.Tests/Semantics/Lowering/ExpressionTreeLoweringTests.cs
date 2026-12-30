using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Semantics.Tests;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Lowering.Tests;

public sealed class ExpressionTreeLoweringTests : CompilationTestBase
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void UnrelatedExpressionTypeDoesNotAcceptLambdaConversion()
    {
        const string source = """
import System.*
namespace Example
class Expression<T> {}
class C {
    static func Build() -> Expression<System.Func<int, bool>> {
        return (x: int) => x > 0
    }
}
""";
        var (compilation, _) = CreateCompilation(source);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV1503");
    }

    [Fact]
    public void Lowerer_LambdaToExpressionTree_RewritesToExpressionFactoryCalls()
    {
        const string source = """
import System.*
import System.Linq.Expressions.*

class C {
    func Build() -> Expression<System.Func<int, bool>> {
        let tree: Expression<System.Func<int, bool>> = (x: int) => x > 0
        return tree
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var methodSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MethodDeclarationSyntax>()
            .Single(m => m.Identifier.Text == "Build");
        var methodSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(methodSyntax));

        var boundBody = Assert.IsType<BoundBlockStatement>(model.GetBoundNode(methodSyntax.Body!));
        var localDeclaration = boundBody.Statements
            .OfType<BoundLocalDeclarationStatement>()
            .Single();
        var initializer = localDeclaration.Declarators.Single().Initializer;
        var conversion = Assert.IsType<BoundConversionExpression>(initializer);
        Assert.IsType<BoundFunctionExpression>(conversion.Expression);

        var lowered = Lowerer.LowerExpression(methodSymbol, conversion);
        var loweredBlock = Assert.IsType<BoundBlockExpression>(lowered);

        var collector = new InvocationCollector();
        collector.VisitBlockExpression(loweredBlock);

        Assert.Contains("Parameter", collector.MethodNames);
        Assert.Contains("Constant", collector.MethodNames);
        Assert.Contains("GreaterThan", collector.MethodNames);
        Assert.Contains("Lambda", collector.MethodNames);
    }

    [Fact]
    public void Lowerer_LambdaToExpressionTree_WithStaticMethodCall_RewritesToExpressionCall()
    {
        const string source = """
import System.*
import System.Linq.Expressions.*

class C {
    func Build() -> Expression<System.Func<int, string>> {
        let tree: Expression<System.Func<int, string>> = (value: int) => Helpers.ToText(value)
        return tree
    }
}

static class Helpers {
    static func ToText(value: int) -> string {
        return value.ToString()
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var methodSyntax = tree.GetRoot()
            .DescendantNodes()
            .OfType<MethodDeclarationSyntax>()
            .Single(m => m.Identifier.Text == "Build");
        var methodSymbol = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(methodSyntax));

        var boundBody = Assert.IsType<BoundBlockStatement>(model.GetBoundNode(methodSyntax.Body!));
        var localDeclaration = boundBody.Statements
            .OfType<BoundLocalDeclarationStatement>()
            .Single();
        var initializer = localDeclaration.Declarators.Single().Initializer;
        var conversion = Assert.IsType<BoundConversionExpression>(initializer);

        var lowered = Lowerer.LowerExpression(methodSymbol, conversion);
        var loweredBlock = Assert.IsType<BoundBlockExpression>(lowered);

        var collector = new InvocationCollector();
        collector.VisitBlockExpression(loweredBlock);

        Assert.Contains("Call", collector.MethodNames);
        Assert.Contains("Lambda", collector.MethodNames);
    }

    private sealed class InvocationCollector : BoundTreeWalker
    {
        public HashSet<string> MethodNames { get; } = new(StringComparer.Ordinal);

        public override void VisitInvocationExpression(BoundInvocationExpression node)
        {
            MethodNames.Add(node.Method.Name);
            base.VisitInvocationExpression(node);
        }
    }
}
