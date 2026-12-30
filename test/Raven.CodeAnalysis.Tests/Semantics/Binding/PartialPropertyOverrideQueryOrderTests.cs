using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class PartialPropertyOverrideQueryOrderTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_PreliminaryTuplePropertyMatchesOverride(bool reverseTrees) =>
        CheckTupleOverride(reverseTrees, TargetPlatform.DotNet);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoCLR_PreliminaryTuplePropertyMatchesOverride(bool reverseTrees) =>
        CheckTupleOverride(reverseTrees, TargetPlatform.NeoCLR);

    private static void CheckTupleOverride(bool reverseTrees, TargetPlatform target)
    {
        var baseTree = SyntaxTree.ParseText("""
            abstract partial class Base {
                internal virtual val Names: (Exposed: string, Implementation: string) => ("A", "B")
            }
            """);
        var derivedTree = SyntaxTree.ParseText("""
            partial class Derived {
                internal override val Names: (Exposed: string, Implementation: string) => ("C", "D")
            }
            """);
        SyntaxTree[] trees = [
            SyntaxTree.ParseText("abstract partial class Base { }"),
            SyntaxTree.ParseText("partial class Derived : Base { }"),
            baseTree,
            derivedTree
        ];
        var references = TestMetadataReferences.Default;
        var options = CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary);
        if (target == TargetPlatform.NeoCLR)
        {
            var corePath = references.OfType<PortableExecutableReference>()
                .Single(reference => Path.GetFileName(reference.FilePath) == "System.Runtime.dll").FilePath!;
            using var core = Mono.Cecil.AssemblyDefinition.ReadAssembly(corePath);
            core.Name.Name = "NeoCLR.CoreProbe";
            core.Name.PublicKey = [];
            using var image = new MemoryStream();
            core.Write(image);
            references = [.. references, MetadataReference.CreateFromImage(image.ToArray())];
            options = CompilationOptions.NeoCLR.WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
                .WithRuntimeTypeOfContract(null);
        }
        var compilation = Compilation.Create("TupleProperty", reverseTrees ? trees.Reverse().ToArray() : trees, references, options);
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var declaration = baseTree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclarePropertySignature(compilation.GetSemanticModel(baseTree), declaration);
        Assert.True(compilation.TryGetPropertySymbol(declaration, out var property));
        var tuple = Assert.IsAssignableFrom<TupleTypeSymbol>(property.Type);
        Assert.Equal(target == TargetPlatform.NeoCLR, tuple is StructuralTupleTypeSymbol);
        Assert.Equal(new[] { "Exposed", "Implementation" }, tuple.TupleElements.Select(element => element.Name));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var derived = derivedTree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var implementation = Assert.IsAssignableFrom<PropertySymbol>(compilation.GetSemanticModel(derivedTree).GetDeclaredSymbol(derived));
        Assert.True(implementation.GetMethod!.IsOverride);
        Assert.True(SymbolEqualityComparer.Default.Equals(tuple, implementation.Type));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("abstract class Container { abstract var Value: int { get; set; } }", true, false, false)]
    [InlineData("open class Container { virtual var Value: int { get; set; } }", false, false, false)]
    [InlineData("class Container { override var Value: int { get; set; } }", false, true, false)]
    [InlineData("class Container { final override var Value: int { get; set; } }", false, true, true)]
    [InlineData("interface Container { var Value: int { get; set; } }", true, false, false)]
    public void PreliminaryAccessors_PreserveInheritanceModifiers(
        string source, bool isAbstract, bool isOverride, bool isFinal)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("PropertySignatureModifiers", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceTypeDeclarationsDeclared();
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        MemberSignatureDeclarationPass.DeclarePropertySignature(compilation.GetSemanticModel(tree), declaration);
        Assert.True(compilation.TryGetPropertySymbol(declaration, out var property));
        foreach (var accessor in new[] { property.GetMethod, property.SetMethod })
        {
            var method = Assert.IsType<SourceMethodSymbol>(accessor);
            Assert.True(method.IsSignatureSkeleton);
            Assert.True(method.IsVirtual);
            Assert.Equal(isAbstract, method.IsAbstract);
            Assert.Equal(isOverride, method.IsOverride);
            Assert.Equal(isFinal, method.IsFinal);
        }
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DerivedPropertyOverride_AdmitsLaterPartialBaseMembers(bool reverseTrees, bool diagnosticsFirst)
    {
        var sources = new[] {
            """
            abstract partial class Visitor<T> { }
            abstract partial class Rewriter : Visitor<int> { }
            class Leaf : Rewriter { override val Value: int => 2 }
            """,
            "abstract partial class Visitor<T> { abstract val Value: T { get; } }",
            "abstract partial class Rewriter : Visitor<int> { override val Value: int => 1 }"
        };
        var trees = sources.Select(source => SyntaxTree.ParseText(source)).ToArray();
        var compilation = Compilation.Create("PartialPropertyOverride", reverseTrees ? trees.Reverse().ToArray() : trees,
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var declaration = trees[0].GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var property = Assert.IsAssignableFrom<PropertySymbol>(compilation.GetSemanticModel(trees[0]).GetDeclaredSymbol(declaration));
        Assert.True(property.GetMethod!.IsOverride);
        Assert.True(property.GetMethod.IsVirtual);
        Assert.Equal("Rewriter", ((SourceMethodSymbol)property.GetMethod).OverriddenMethod?.ContainingType.Name);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    public static IEnumerable<object[]> GeneratedPartOrders()
    {
        foreach (var order in new[] { "012", "021", "102", "120", "201", "210" })
        {
            yield return [order, false];
            yield return [order, true];
        }
    }

    [Theory]
    [Trait("Target", "Shared")]
    [MemberData(nameof(GeneratedPartOrders))]
    public void AbstractPropertyImplementedInGeneratedPartIsVisibleFromHandwrittenPart(string order, bool diagnosticsFirst)
    {
        var sources = new[] {
            "partial class Leaf { val Count: int => Values.Count }",
            "partial class Leaf : Base { override val Values: Box<int> { get { return Box<int>() } } }",
            "abstract class Base { abstract val Values: Box<int> { get; } }; struct Box<T> { val Count: int => 0 }"
        };
        var trees = sources.Select(source => SyntaxTree.ParseText(source)).ToArray();
        var compilation = Compilation.Create("GeneratedPartOverride", order.Select(index => trees[index - '0']).ToArray(),
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var propertySyntax = trees[0].GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var property = Assert.IsAssignableFrom<PropertySymbol>(compilation.GetSemanticModel(trees[0]).GetDeclaredSymbol(propertySyntax));
        Assert.Equal(SpecialType.System_Int32, property.Type.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var implementation = Assert.Single(property.ContainingType.GetMembers("Values").OfType<PropertySymbol>());
        Assert.Equal("Base", ((SourceMethodSymbol)implementation.GetMethod!).OverriddenMethod?.ContainingType.Name);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void UnrelatedPartialMemberDoesNotSatisfyAbstractProperty()
    {
        var trees = new[] {
            SyntaxTree.ParseText("abstract class Base { abstract val Value: int { get; } }; partial class Leaf : Base { }"),
            SyntaxTree.ParseText("partial class Leaf { val Other: int => 1 }")
        };
        var compilation = Compilation.Create("MissingPartialOverride", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Id == "RAV0330");
    }
}
