using System.Linq;

using Microsoft.CodeAnalysis;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Shouldly;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class RangeAndIndexSemanticTests : CompilationTestBase
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("^true")]
    [InlineData("true..3")]
    [InlineData("1..=true")]
    [InlineData("1..^true")]
    public void RangeOrIndex_InvalidOperand_ReportsConversionAtOperand(string expression)
    {
        var source = $"let value = {expression}";
        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(CompilerDiagnostics.CannotConvertFromTypeToType, diagnostic.Descriptor);
        var span = diagnostic.Location.SourceSpan;
        Assert.Equal("true", source.Substring(span.Start, span.Length));
    }

    [Fact]
    public void IndexExpression_HasIndexTypeAndFromEndFlag()
    {
        const string source = "let value = ^2";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var indexSyntax = tree.GetRoot().DescendantNodes().OfType<IndexExpressionSyntax>().Single();
        var boundIndex = model.GetBoundNode(indexSyntax).ShouldBeOfType<BoundIndexExpression>();

        boundIndex.IsFromEnd.ShouldBeTrue();
        boundIndex.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("Index");
        boundIndex.Value.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(2);
    }

    [Fact]
    public void RangeExpression_TracksEndpoints()
    {
        const string source = "let range = ^2..^0";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var rangeSyntax = tree.GetRoot().DescendantNodes().OfType<RangeExpressionSyntax>().Single();
        var boundRange = model.GetBoundNode(rangeSyntax).ShouldBeOfType<BoundRangeExpression>();

        boundRange.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat).ShouldBe("Range");

        boundRange.Left.ShouldNotBeNull();
        boundRange.Left!.IsFromEnd.ShouldBeTrue();
        boundRange.Left.Value.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(2);

        boundRange.Right.ShouldNotBeNull();
        boundRange.Right!.IsFromEnd.ShouldBeTrue();
        boundRange.Right.Value.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(0);
    }

    [Fact]
    public void RangeExpression_WithExclusiveUpperBound_MarksExclusiveFlag()
    {
        const string source = "let range = 2..10";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var rangeSyntax = tree.GetRoot().DescendantNodes().OfType<RangeExpressionSyntax>().Single();
        var boundRange = model.GetBoundNode(rangeSyntax).ShouldBeOfType<BoundRangeExpression>();

        boundRange.IsUpperExclusive.ShouldBeTrue();
        rangeSyntax.EqualsToken.Kind.ShouldBe(SyntaxKind.None);
    }

    [Fact]
    public void ArrayAccess_UsesIndexExpression()
    {
        const string source = """
let values: int[] = [1, 2, 3]
let last = values[^1]
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var elementAccess = tree.GetRoot().DescendantNodes().OfType<ElementAccessExpressionSyntax>().Single();
        var boundElementAccess = model.GetBoundNode(elementAccess).ShouldBeOfType<BoundArrayAccessExpression>();

        var index = boundElementAccess.Indices.Single().ShouldBeOfType<BoundIndexExpression>();
        index.IsFromEnd.ShouldBeTrue();
        index.Value.ShouldBeOfType<BoundLiteralExpression>().Value.ShouldBe(1);
    }

    [Fact]
    public void ArrayAccess_WithRange_BindsToSubArrayInvocation()
    {
        const string source = """
let values: int[] = [1, 2, 3, 4]
let middle = values[1..3]
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var elementAccess = tree.GetRoot().DescendantNodes().OfType<ElementAccessExpressionSyntax>().Single();
        var boundAccess = model.GetBoundNode(elementAccess).ShouldBeOfType<BoundInvocationExpression>();

        boundAccess.Method.Name.ShouldBe("GetSubArray");
        boundAccess.Method.ContainingType.ToFullyQualifiedMetadataName().ShouldBe("System.Runtime.CompilerServices.RuntimeHelpers");
        boundAccess.Type.ShouldNotBeNull();
        var arrayType = boundAccess.Type.ShouldBeAssignableTo<ArrayTypeSymbol>();
        arrayType.ElementType.SpecialType.ShouldBe(SpecialType.System_Int32);
    }

    [Fact]
    public void IndexerResolution_UsesSystemIndexAndSystemRangeArgumentTypes()
    {
        const string source = """
import System.*

let buffer = LocalBuffer()
let tail = buffer[1..]
let i = ^1
let last = buffer[i]

class LocalBuffer {
    val self[i: Index]: int {
        get => 1;
    }

    val self[r: Range]: int[] {
        get => [2, 3];
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        diagnostics.ShouldBeEmpty();

        var model = compilation.GetSemanticModel(tree);
        var accesses = tree.GetRoot().DescendantNodes().OfType<ElementAccessExpressionSyntax>().ToArray();
        accesses.Length.ShouldBe(2);

        var rangeAccess = model.GetBoundNode(accesses[0]).ShouldBeOfType<BoundIndexerAccessExpression>();
        rangeAccess.Indexer.GetMethod!.Parameters.Length.ShouldBe(1);
        rangeAccess.Indexer.GetMethod.Parameters[0].Type.ToFullyQualifiedMetadataName().ShouldBe("System.Range");

        var indexAccess = model.GetBoundNode(accesses[1]).ShouldBeOfType<BoundIndexerAccessExpression>();
        indexAccess.Indexer.GetMethod!.Parameters.Length.ShouldBe(1);
        indexAccess.Indexer.GetMethod.Parameters[0].Type.ToFullyQualifiedMetadataName().ShouldBe("System.Index");
    }
}
