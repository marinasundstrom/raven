using System;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class IfExpressionTests : DiagnosticTestBase
{
    [Theory, Trait("Target", "DotNet")]
    [InlineData("sequence", "array")]
    [InlineData("array", "sequence")]
    public void InferredInterfaceBranch_AcceptsImplementingValueType(string left, string right)
    {
        var tree = SyntaxTree.ParseText($$"""
            import System.Collections.Generic.*
            import System.Collections.Immutable.*

            func Pick(flag: bool, sequence: IEnumerable<int>, array: ImmutableArray<int>) -> IEnumerable<int> {
                let value = if flag { {{left}} } else { {{right}} }
                return value
            }
            """);
        var compilation = Compilation.Create("InterfaceBranch", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var expression = tree.GetRoot().DescendantNodes().OfType<IfExpressionSyntax>().Single();
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.GetSemanticModel(tree).GetTypeInfo(expression).Type);
        Assert.Equal("System.Collections.Generic.IEnumerable`1", type.OriginalDefinition.ToFullyQualifiedMetadataName());
        Assert.Equal(SpecialType.System_Int32, Assert.Single(type.TypeArguments).SpecialType);
    }

    [Theory]
    [InlineData(";")]
    [InlineData("\n0")]
    [Trait("Target", "Shared")]
    public void TerminatedOrNonFinalConditionalRemainsAStatement(string suffix)
    {
        var tree = SyntaxTree.ParseText($$"""
            let value = {
                if true { 1 } else { 2 }{{suffix}}
            }
            """);
        Assert.Empty(tree.GetDiagnostics());
        Assert.Single(tree.GetRoot().DescendantNodes().OfType<IfStatementSyntax>());
        Assert.Empty(tree.GetRoot().DescendantNodes().OfType<IfExpressionSyntax>());
    }

    [Theory]
    [InlineData("if inner { Left() } else { Right() }")]
    [InlineData("if inner then Left() else Right()")]
    [Trait("Target", "Shared")]
    public void NestedTailConditionalSuppliesBlockValue(string conditional)
    {
        var tree = SyntaxTree.ParseText($$"""
            abstract class Node { }
            class Left : Node { }
            class Right : Node { }
            class Probe {
                static func Pick(outer: bool, inner: bool) -> Node {
                    let value: Node = if outer {
                        {{conditional}}
                    } else { Left() }
                    return value
                }
            }
            """);
        var compilation = Compilation.Create("NestedTailConditional", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var expressions = tree.GetRoot().DescendantNodes().OfType<IfExpressionSyntax>().ToArray();
        Assert.Equal(2, expressions.Length);
        var model = compilation.GetSemanticModel(tree);
        Assert.All(expressions, expression => Assert.Equal("Node", model.GetTypeInfo(expression).Type!.Name));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void SiblingBranchesInferTheirAbstractBaseClass()
    {
        var tree = SyntaxTree.ParseText("""
            abstract class Node { }
            class Left : Node { }
            class Right : Node { }
            class Probe {
                static func Pick(flag: bool) -> object {
                    let value = if flag { Left() } else { Right() }
                    return value
                }
            }
            """);
        var compilation = Compilation.Create("AbstractBranchBase", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var expression = tree.GetRoot().DescendantNodes().OfType<IfExpressionSyntax>().Single();
        Assert.Equal("Node", compilation.GetSemanticModel(tree).GetTypeInfo(expression).Type!.Name);
    }

    [Fact]
    public void IfExpression_WithElse_BindsToBoundIfExpression()
    {
        const string source = """
let flag = true
let value = if flag 1 else 2
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "if_expression_bound_shape",
            [tree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var ifExpression = tree.GetRoot()
            .DescendantNodes()
            .OfType<IfExpressionSyntax>()
            .Single();

        var boundIf = Assert.IsType<BoundIfExpression>(model.GetBoundNode(ifExpression));
        Assert.IsType<BoundLiteralExpression>(boundIf.ThenBranch);
        Assert.IsType<BoundLiteralExpression>(boundIf.ElseBranch);
    }

    [Fact]
    public void IfExpressionWithoutElse_ReportsDiagnostic()
    {
        const string code = """
let value = if true {
    42
}
""";

        var verifier = CreateVerifier(code,
            [new DiagnosticResult("RAV1901").WithAnySpan()]);

        verifier.Verify();
    }

    [Fact]
    public void IfExpressionWithElse_AllowsAssignment()
    {
        const string code = """
let value = if true {
    42
} else {
    0
}
""";

        var verifier = CreateVerifier(code);

        verifier.Verify();
    }

    [Fact]
    public void IfPatternExpression_WithElse_BindsPatternAndResult()
    {
        const string source = """
union Maybe {
    case Some(value: int)
    case None
}

let option: Maybe = .Some(42)
let value = if let .Some(x) = option {
    x
} else {
    0
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create(
            "if_pattern_expression_bound_shape",
            [tree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var ifExpression = tree.GetRoot()
            .DescendantNodes()
            .OfType<IfPatternExpressionSyntax>()
            .Single();

        var boundIf = Assert.IsType<BoundIfExpression>(model.GetBoundNode(ifExpression));
        Assert.IsType<BoundIsPatternExpression>(boundIf.Condition);
        boundIf.Type.SpecialType.ShouldBe(SpecialType.System_Int32);

        var designation = ifExpression.Pattern
            .DescendantNodesAndSelf()
            .OfType<SingleVariableDesignationSyntax>()
            .Single();
        var symbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(designation));
        symbol.Type.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void IfPatternExpression_PatternLocalIsNotVisibleInElse()
    {
        const string code = """
union Maybe {
    case Some(value: int)
    case None
}

let option: Maybe = .Some(42)
let value = if let .Some(x) = option {
    x
} else {
    x
}
""";

        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create(
            "if_pattern_expression_else_scope",
            [tree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var diagnostics = compilation.GetDiagnostics();
        Assert.Contains(
            diagnostics,
            diagnostic => diagnostic.Descriptor == CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext);

        var model = compilation.GetSemanticModel(tree);
        var elseIdentifier = tree.GetRoot()
            .DescendantNodes()
            .OfType<ElseExpressionClauseSyntax>()
            .Single()
            .Expression
            .DescendantNodesAndSelf()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "x");

        model.GetSymbolInfo(elseIdentifier).Symbol.ShouldBeNull();
    }

    [Fact]
    public void IfPatternExpressionWithoutElse_ReportsDiagnostic()
    {
        const string code = """
union Maybe {
    case Some(value: int)
    case None
}

let option: Maybe = .Some(42)
let value = if let .Some(x) = option {
    x
}
""";

        var verifier = CreateVerifier(
            code,
            [new DiagnosticResult("RAV1901").WithAnySpan()]);

        verifier.Verify();
    }

    [Fact]
    public void IfExpressionWithoutBraces_AllowsAssignment()
    {
        const string code = """
let value = if true
    42
else
    0
""";

        var verifier = CreateVerifier(code);
        verifier.Verify();
    }

    [Theory]
    [InlineData("let value = if true then 42 else 0")]
    [InlineData("""
let value = if true then
    42
else
    0
""")]
    [InlineData("""
let value = if true then {
    42
} else {
    0
}
""")]
    public void IfExpression_WithThen_AllowsExpressionOrBlockBranches(string code)
    {
        var tree = SyntaxTree.ParseText(code);
        var ifExpression = tree.GetRoot().DescendantNodes().OfType<IfExpressionSyntax>().Single();

        ifExpression.ThenKeyword.Kind.ShouldBe(SyntaxKind.ThenKeyword);
        CreateVerifier(code).Verify();
    }

    [Fact]
    public void IfPatternExpression_WithThen_BindsPatternAndResult()
    {
        const string code = """
union Maybe {
    case Some(value: int)
    case None
}

let option: Maybe = .Some(42)
let value = if let .Some(x) = option then x else 0
""";

        var tree = SyntaxTree.ParseText(code);
        var ifExpression = tree.GetRoot().DescendantNodes().OfType<IfPatternExpressionSyntax>().Single();

        ifExpression.ThenKeyword.Kind.ShouldBe(SyntaxKind.ThenKeyword);
        CreateVerifier(code).Verify();
    }

    [Fact]
    public void Then_RemainsAvailableAsAnIdentifier()
    {
        const string code = """
let then = 42
let value = then
""";

        CreateVerifier(code).Verify();
    }

    [Fact]
    public void IfExpressionWithoutTargetType_IncompatibleBranches_ReportsDiagnostic()
    {
        const string code = """
let input = 2
let result = if input == 2 { 2 } else { false }
""";

        var verifier = CreateVerifier(code,
            [new DiagnosticResult("RAV1503").WithAnySpan().WithArguments("int", "bool")]);

        verifier.Verify();
    }
}
