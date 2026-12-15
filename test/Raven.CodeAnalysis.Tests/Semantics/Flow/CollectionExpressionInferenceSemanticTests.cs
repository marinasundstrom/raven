using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class CollectionExpressionInferenceSemanticTests : DiagnosticTestBase
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void NonGenericEnumerableDoesNotInferContainerArgument()
    {
        var tree = SyntaxTree.ParseText("""
            interface Bag<T> : System.Collections.IEnumerable {}
            class Probe {
                static func Copy(items: Bag<string>) -> object {
                    let copy = [...items]
                    return copy
                }
            }
            """);
        var compilation = Compilation.Create("UntypedSpread", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var literal = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetTypeInfo(literal).Type);
        Assert.Equal(SpecialType.System_Object, Assert.Single(type.TypeArguments).SpecialType);
    }

    [Fact]
    public void SpreadInference_WithoutTargetType_UsesListDefault()
    {
        const string source = """
import System.Collections.Immutable.*

let list: ImmutableList<int> = [2, 3, 4]
let newList = [7, ...list, 5]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);

        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Any(element => element is SpreadElementSyntax) && expression.Elements.Count > 1);

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        Assert.Equal("List<int>", bound.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void SpreadInference_WithoutTargetType_MultipleSpreadsSameConcreteType_UsesListDefault()
    {
        const string source = """
import System.Collections.Immutable.*

let a: ImmutableList<int> = [1, 2]
let b: ImmutableList<int> = [3, 4]
let merged = [...a, ...b]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);

        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Count == 2 && expression.Elements.All(element => element is SpreadElementSyntax));

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        Assert.Equal("List<int>", bound.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void SpreadInference_WithoutTargetType_MultipleConcreteSpreadTypes_UsesListDefault()
    {
        const string source = """
import System.Collections.Immutable.*
import System.Collections.Generic.*

let a: ImmutableList<int> = [1, 2]
let b: List<int> = [3, 4]
let merged = [...a, ...b]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);

        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Count == 2 && expression.Elements.All(element => element is SpreadElementSyntax));

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        Assert.Equal("List<int>", bound.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void SpreadInference_ExplicitTargetType_WinsOverConflictingSpreadTypes()
    {
        const string source = """
import System.Collections.Immutable.*
import System.Collections.Generic.*

let a: ImmutableList<int> = [1, 2]
let b: List<int> = [3, 4]
let merged: List<int> = [...a, ...b]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);

        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Count == 2 && expression.Elements.All(element => element is SpreadElementSyntax));

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        Assert.Equal("List<int>", bound.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat));
    }

    [Fact]
    public void NoTargetType_NumericElements_InferMostPreciseCompatibleNumericList()
    {
        const string source = """
let inferred = [1, 2.0]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);

        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var immutableListType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", immutableListType.MetadataName);
        Assert.Equal(SpecialType.System_Double, immutableListType.TypeArguments.Single().SpecialType);
    }

    [Fact]
    public void NoTargetType_PlainCollectionLiteral_InfersList()
    {
        const string source = """
let inferred = [1, 2, 3]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var immutableListType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", immutableListType.MetadataName);
        Assert.Equal("Int32", immutableListType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void NoTargetType_DictionaryLiteral_InfersDictionary()
    {
        const string source = """
let inferred = ["a": 1, "b": 2]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundDictionaryExpression>(model.GetBoundNode(collection));
        var dictionaryType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("Dictionary`2", dictionaryType.MetadataName);
        Assert.Equal(SpecialType.System_String, dictionaryType.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Int32, dictionaryType.TypeArguments[1].SpecialType);
    }

    [Fact]
    public void NoTargetType_MutableDictionaryLiteral_InfersDictionary()
    {
        const string source = """
let inferred = ["a": 1, "b": 2]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundDictionaryExpression>(model.GetBoundNode(collection));
        var dictionaryType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("Dictionary`2", dictionaryType.MetadataName);
        Assert.Equal(SpecialType.System_String, dictionaryType.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Int32, dictionaryType.TypeArguments[1].SpecialType);
    }

    [Fact]
    public void NoTargetType_DictionarySpreadLiteral_InfersDictionary()
    {
        const string source = """
import System.Collections.Generic.*

let other: Dictionary<string, int> = ["b": 2]
let inferred = [..."a": 1, ...other, "c": 3]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Any(static element => element is DictionarySpreadElementSyntax or SpreadElementSyntax));

        var bound = Assert.IsType<BoundDictionaryExpression>(model.GetBoundNode(collection));
        var dictionaryType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("Dictionary`2", dictionaryType.MetadataName);
        Assert.Equal(SpecialType.System_String, dictionaryType.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Int32, dictionaryType.TypeArguments[1].SpecialType);
    }

    [Fact]
    public void NoTargetType_DictionaryComprehension_InfersDictionary()
    {
        const string source = """
let inferred = [for key in [|"a", "bb"|] => key: key.Length]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundDictionaryExpression>(model.GetBoundNode(collection));
        var dictionaryType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("Dictionary`2", dictionaryType.MetadataName);
        Assert.Equal(SpecialType.System_String, dictionaryType.TypeArguments[0].SpecialType);
        Assert.Equal(SpecialType.System_Int32, dictionaryType.TypeArguments[1].SpecialType);
    }

    [Fact]
    public void NoTargetType_MutableCollectionLiteral_InfersMutableList()
    {
        const string source = """
let inferred = [1, 2, 3]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var listType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", listType.MetadataName);
        Assert.Equal("Int32", listType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void NoTargetType_ExplicitArrayLiteral_InfersFixedArray()
    {
        const string source = """
let inferred = [|1, 2, 3|]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<ArrayExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var arrayType = Assert.IsAssignableFrom<ArrayTypeSymbol>(bound.Type);
        Assert.True(arrayType.IsFixedArray);
        Assert.Equal(3, arrayType.FixedLength);
    }

    [Fact]
    public void NoTargetType_ExplicitArrayLiteralWithSpread_PreservesArrayInference()
    {
        const string source = """
let prefix = [|1, 2|]
let inferred = [|...prefix, 3|]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<ArrayExpressionSyntax>()
            .Single(static expression => expression.Elements.Any(element => element is SpreadElementSyntax));

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var arrayType = Assert.IsAssignableFrom<ArrayTypeSymbol>(bound.Type);
        Assert.True(arrayType.IsFixedArray);
        Assert.Equal(3, arrayType.FixedLength);
    }

    [Fact]
    public void ImmutableArrayTarget_PlainCollectionExpression_BindsToImmutableArray()
    {
        const string source = """
import System.Collections.Immutable.*

let values: ImmutableArray<int> = [1, 2, 3]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(collection));
        var targetType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("ImmutableArray`1", targetType.MetadataName);
        Assert.Equal("Int32", targetType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void ImmutableArrayTarget_ExpressionBodiedMethodCollectionExpression_BindsToImmutableArray()
    {
        const string source = """
import System.Collections.Immutable.*

class Factory {
    static func Create() -> ImmutableArray<int> => [1, 2, 3]
}
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(collection));
        var targetType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("ImmutableArray`1", targetType.MetadataName);
        Assert.Equal("Int32", targetType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void ImmutableArrayTarget_ObjectInitializerPropertyCollectionExpression_BindsToImmutableArray()
    {
        const string source = """
import System.Collections.Immutable.*

class Box {
    var Values: ImmutableArray<int> = []
}

let box = Box {
    Values = [1, 2, 3]
}
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void ImmutableArrayTarget_PlainCollectionExpression_UsesTargetElementType()
    {
        const string source = """
import System.Collections.Immutable.*

interface IBase {}
class Derived : IBase {}

let values: ImmutableArray<IBase> = [Derived()]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Count == 1);

        var bound = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(collection));
        var targetType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("ImmutableArray`1", targetType.MetadataName);
        Assert.Equal("IBase", targetType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void ArrayTarget_CommaSeparatedCollectionExpression_Binds()
    {
        const string source = """
let values: int[] = [1, 2, 3]
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void ListTarget_CommaSeparatedCollectionExpression_Binds()
    {
        const string source = """
import System.Collections.Generic.*

let values: List<int> = [1, 2, 3]
""";

        CreateVerifier(source).Verify();
    }

    [Fact]
    public void NoTargetType_CollectionLiteralWithSpread_InfersList()
    {
        const string source = """
let values: int[] = [1, 2]
let inferred = [...values, 3]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Any(element => element is SpreadElementSyntax));

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var listType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", listType.MetadataName);
        Assert.Equal("Int32", listType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void NoTargetType_CollectionLiteralWithFixedSpread_InfersList()
    {
        const string source = """
let values: int[2] = [1, 2]
let inferred = [...values, 3]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot()
            .DescendantNodes()
            .OfType<CollectionExpressionSyntax>()
            .Single(static expression => expression.Elements.Any(element => element is SpreadElementSyntax));

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var listType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", listType.MetadataName);
        Assert.Equal("Int32", listType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void NoTargetType_CollectionLiteralWithConstantRangeElement_InfersList()
    {
        const string source = """
let inferred = [1..=3]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var listType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", listType.MetadataName);
        Assert.Equal("Int32", listType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void NoTargetType_CollectionLiteralWithExclusiveConstantRangeElement_InfersList()
    {
        const string source = """
let inferred = [1..4]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var listType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", listType.MetadataName);
        Assert.Equal("Int32", listType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void NoTargetType_CollectionLiteralWithMixedConstantRangeElement_InfersList()
    {
        const string source = """
let inferred = [1, 3..=4, 9]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var listType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", listType.MetadataName);
        Assert.Equal("Int32", listType.TypeArguments.Single().MetadataName);
    }

    [Fact]
    public void NoTargetType_CollectionLiteralWithConstRangeEndpoint_InfersList()
    {
        const string source = """
const MAX_VALUE = 10
let inferred = [3..=MAX_VALUE]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var listType = Assert.IsAssignableFrom<NamedTypeSymbol>(bound.Type);
        Assert.Equal("List`1", listType.MetadataName);
        Assert.Equal("Int32", listType.TypeArguments.Single().MetadataName);
    }

    [Theory]
    [InlineData("let values = [|0..=2147483647|]")]
    [InlineData("let values = [|0..2147483647, 42|]")]
    [InlineData("let values: int[2] = [0..=2147483647]")]
    [InlineData("let values: int[] = [0..=2147483647]")]
    public void OversizedConstantArray_ReportsLengthDiagnostic(string source)
    {
        CreateVerifier(source, [new DiagnosticResult("RAV0385").WithAnySpan()]).Verify();
    }

    [Fact]
    public void NoTargetType_ExplicitArrayLiteralWithConstRangeEndpoint_InfersFixedArray()
    {
        const string source = """
const MAX_VALUE = 10
let inferred = [|3..=MAX_VALUE|]
""";

        var verifier = CreateVerifier(source);
        var run = verifier.GetResult();

        Assert.Empty(run.UnexpectedDiagnostics);
        Assert.Empty(run.MissingDiagnostics);

        var tree = run.Compilation.SyntaxTrees.Single();
        var model = run.Compilation.GetSemanticModel(tree);
        var collection = tree.GetRoot().DescendantNodes().OfType<ArrayExpressionSyntax>().Single();

        var bound = Assert.IsType<BoundCollectionExpression>(model.GetBoundNode(collection));
        var arrayType = Assert.IsAssignableFrom<ArrayTypeSymbol>(bound.Type);
        Assert.True(arrayType.IsFixedArray);
        Assert.Equal(8, arrayType.FixedLength);
    }

    [Fact]
    public void NoTargetType_IncompatibleElements_DoNotInferObjectArray()
    {
        const string source = """
let inferred = [1, true]
""";

        var verifier = CreateVerifier(source, [
            new DiagnosticResult("RAV1503").WithAnySpan().WithArguments("int", "bool")
        ]);

        verifier.Verify();
    }
}
