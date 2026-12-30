using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class TupleTypeSemanticTests
{
    [Theory]
    [InlineData("(int First, int Second)")]
    [InlineData("(first: int second: string)")]
    public void MissingTupleSeparatorProducesDiagnosticsWithoutCrashing(string type)
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ func Read() -> {type} {{ throw null }} }}");
        var compilation = Compilation.Create("TupleRecovery", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoCLR_InferredTupleNames_AreStructuralElements()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Run() -> int {
                    let left = 1
                    let right = 2
                    let pair = (left, right)
                    return pair.left + pair.right
                }
            }
            """);
        var compilation = Compilation.Create("NativeTupleNames", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(TargetPlatform.NeoCLR));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var tuple = tree.GetRoot().DescendantNodes().OfType<TupleExpressionSyntax>().Single();
        var type = Assert.IsType<StructuralTupleTypeSymbol>(model.GetTypeInfo(tuple).Type);
        Assert.Equal(new[] { "left", "right" }, type.TupleElements.Select(element => element.Name));
    }

    [Theory]
    [InlineData("(left, right)", "left", "right")]
    [InlineData("(holder.Value, right)", "Value", "right")]
    [InlineData("(left, left)", "Item1", "Item2")]
    [InlineData("(left: 0, left)", "left", "Item2")]
    [InlineData("(left, left: 0)", "Item1", "left")]
    [InlineData("(Item0, Item01)", "Item0", "Item01")]
    [InlineData("(Rest, Item3)", "Item1", "Item2")]
    [InlineData("(left + 1, right)", "Item1", "right")]
    [Trait("Target", "Shared")]
    public void TupleExpression_InfersUniqueElementNames(string expression, string first, string second)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Holder { val Value: int => 1 }
            let left = 1
            let right = 2
            let Rest = 3
            let Item3 = 4
            let Item0 = 5
            let Item01 = 6
            let holder = Holder()
            let pair = {{expression}}
            """);
        var compilation = Compilation.Create("InferredTuple", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var tuple = tree.GetRoot().DescendantNodes().OfType<TupleExpressionSyntax>().Single();
        var type = Assert.IsAssignableFrom<TupleTypeSymbol>(compilation.GetSemanticModel(tree).GetTypeInfo(tuple).Type);
        Assert.Equal(new[] { first, second }, type.TupleElements.Select(element => element.Name));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [InlineData("(x, x, x)", "Item1", "Item2", "Item3")]
    [InlineData("(x, x: 0, x)", "Item1", "x", "Item3")]
    [InlineData("(x: 0, x, X)", "x", "Item2", "X")]
    [InlineData("(x, X, x: 0)", "Item1", "X", "x")]
    [Trait("Target", "Shared")]
    public void TupleExpression_OnlyDropsCollidingInferredNames(string expression, string first, string second, string third)
    {
        var tree = SyntaxTree.ParseText($$"""
            let x = 1
            let X = 2
            let triple = {{expression}}
            """);
        var compilation = Compilation.Create("TupleCollisions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var tuple = tree.GetRoot().DescendantNodes().OfType<TupleExpressionSyntax>().Single();
        var type = Assert.IsAssignableFrom<TupleTypeSymbol>(compilation.GetSemanticModel(tree).GetTypeInfo(tuple).Type);
        Assert.Equal(new[] { first, second, third }, type.TupleElements.Select(element => element.Name));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void UnderlyingTupleType_IsOnlyPresentForTupleSymbols()
    {
        var source = """
class Widget {}
let value: (id: int, name: string) = (1, "Raven")
""";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var widget = Assert.IsAssignableFrom<NamedTypeSymbol>(
            model.GetDeclaredSymbol(root.DescendantNodes().OfType<ClassDeclarationSyntax>().Single()));
        var declarator = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var tuple = Assert.IsAssignableFrom<TupleTypeSymbol>(
            model.GetTypeInfo(declarator.TypeAnnotation!.Type).Type);
        var stringType = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetSpecialType(SpecialType.System_String));
        var unitType = Assert.IsAssignableFrom<NamedTypeSymbol>(
            compilation.GetSpecialType(SpecialType.System_Unit));

        Assert.Null(widget.UnderlyingTupleType);
        Assert.Null(stringType.UnderlyingTupleType);
        Assert.Null(unitType.UnderlyingTupleType);
        Assert.NotNull(tuple.UnderlyingTupleType);
        Assert.True(tuple.IsTupleType);
        Assert.StartsWith("ValueTuple", tuple.UnderlyingTupleType.MetadataName, StringComparison.Ordinal);
        Assert.Null(tuple.UnderlyingTupleType.UnderlyingTupleType);
    }

    [Fact]
    public void TupleTypeSyntax_BindsToTupleTypeSymbol_WithNames()
    {
        var source = """
        let t: (id: int, name: string) = (1, "")
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var type = model.GetTypeInfo(declarator.TypeAnnotation!.Type).Type;

        var tuple = Assert.IsAssignableFrom<TupleTypeSymbol>(type);
        Assert.Collection(tuple.TupleElements,
            e => { Assert.Equal("id", e.Name); Assert.Equal(SpecialType.System_Int32, e.Type.SpecialType); },
            e => { Assert.Equal("name", e.Name); Assert.Equal(SpecialType.System_String, e.Type.SpecialType); });
    }

    [Fact]
    public void TupleSymbol_PublicMemberQueries_UseProjectedAndUnderlyingMembers()
    {
        var source = "let t: (id: int, name: string) = (1, \"Raven\")";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var tuple = Assert.IsAssignableFrom<TupleTypeSymbol>(model.GetTypeInfo(declarator.TypeAnnotation!.Type).Type);

        Assert.True(tuple.IsMemberDefined("id", out var id));
        Assert.Equal(SymbolKind.Field, id?.Kind);
        Assert.True(tuple.IsMemberDefined("ToString", out var toString));
        Assert.Equal(SymbolKind.Method, toString?.Kind);
        Assert.Null(tuple.LookupType("DoesNotExist"));
        Assert.Same(tuple, tuple.Construct());
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_TupleElements_AreCompleteProjectedFieldSymbols()
    {
        var source = "let t: (id: int, name: string) = (1, \"Raven\")";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);
        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var tuple = Assert.IsAssignableFrom<TupleTypeSymbol>(model.GetTypeInfo(declarator.TypeAnnotation!.Type).Type);
        var id = Assert.IsType<TupleFieldSymbol>(tuple.TupleElements[0]);

        Assert.IsNotType<PEFieldSymbol>(id);
        Assert.StartsWith("ValueTuple", id.ContainingType.Name, StringComparison.Ordinal);
        Assert.Same(id.ContainingType, id.ContainingSymbol);
        Assert.NotNull(id.ContainingAssembly);
        Assert.NotNull(id.ContainingModule);
        Assert.NotNull(id.ContainingNamespace);
        Assert.Equal("Item1", id.MetadataName);
        Assert.Equal(RefKind.None, id.RefKind);
        Assert.False(id.IsConst);
        Assert.False(id.IsRequired);
        Assert.False(id.IsReadOnly);
        Assert.False(id.IsStatic);
        Assert.Null(id.GetConstantValue());
        Assert.Equal<AttributeData>(id.UnderlyingField.GetAttributes(), id.GetAttributes());
    }

    [Fact]
    public void TupleExpression_TargetTyped_UsesDeclaredType_IgnoringNames()
    {
        var source = """
        let pair: (id: int, name: string) = (no: 42, identifier: "answer")
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);

        Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var initializerType = model.GetTypeInfo(declarator.Initializer!.Value).Type;
        var annotationType = model.GetTypeInfo(declarator.TypeAnnotation!.Type).Type;

        Assert.True(SymbolEqualityComparer.Default.Equals(annotationType, initializerType));
    }

    [Fact]
    public void TupleExpression_TargetTyped_WithoutNames_Succeeds()
    {
        var source = """
        let pair: (int, string) = (42, "Bar")
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);

        Assert.Empty(compilation.GetDiagnostics());

        var model = compilation.GetSemanticModel(tree);
        var declarator = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var initializerType = model.GetTypeInfo(declarator.Initializer!.Value).Type;
        var annotationType = model.GetTypeInfo(declarator.TypeAnnotation!.Type).Type;

        Assert.True(SymbolEqualityComparer.Default.Equals(annotationType, initializerType));
    }

    [Fact]
    public void NamedTuple_ReturnedFromFunction_PreservesNamesForMemberAccess()
    {
        var source = """
        let person = GetPerson("Bob", 40)
        let name = person.name
        let age = person.age

        func GetPerson(name: string, age: int) -> (name: string, age: int) {
            return (name, age)
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);

        Assert.Empty(compilation.GetDiagnostics().Where(static diagnostic => diagnostic.Severity == DiagnosticSeverity.Error));

        var model = compilation.GetSemanticModel(tree);
        var declarators = tree.GetRoot()
            .DescendantNodes()
            .OfType<VariableDeclaratorSyntax>()
            .ToDictionary(static declarator => declarator.Identifier.ValueText);

        var person = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators["person"]));
        var personType = Assert.IsAssignableFrom<TupleTypeSymbol>(person.Type);
        Assert.Collection(
            personType.TupleElements,
            element =>
            {
                Assert.Equal("name", element.Name);
                Assert.Equal(SpecialType.System_String, element.Type.SpecialType);
            },
            element =>
            {
                Assert.Equal("age", element.Name);
                Assert.Equal(SpecialType.System_Int32, element.Type.SpecialType);
            });

        var name = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators["name"]));
        var age = Assert.IsAssignableFrom<LocalSymbol>(model.GetDeclaredSymbol(declarators["age"]));
        Assert.Equal(SpecialType.System_String, name.Type.SpecialType);
        Assert.Equal(SpecialType.System_Int32, age.Type.SpecialType);
    }

    [Theory]
    [InlineData("byte", "255", null)]
    [InlineData("byte", "250 + 5", null)]
    [InlineData("byte", "256", "RAV1503")]
    [InlineData("byte", "input", "RAV1503")]
    [InlineData("string", "Read", "RAV2201")]
    [InlineData("() -> string", "Read", "RAV2203")]
    [InlineData("() -> int", "Read", null)]
    [Trait("Target", "Shared")]
    public void TupleExpression_ConvertsEachValueAgainstItsSlot(string target, string value, string? error)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe {
                static func Read() -> int => 42

                static func Run(input: int) {
                    let pair: (first: {{target}}, second: int) = ({{value}}, 0)
                }
            }
            """);
        var compilation = Compilation.Create("TupleConversions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (error is null)
        {
            Assert.Empty(errors);
            return;
        }

        var diagnostic = Assert.Single(errors);
        Assert.Equal(error, diagnostic.Id);
        var tuple = tree.GetRoot().DescendantNodes().OfType<TupleExpressionSyntax>().Single();
        Assert.Equal(tuple.Arguments[0].Expression.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void TupleExpression_TargetTypedMismatch_ReportsDiagnostic()
    {
        var source = "let t: (int, string) = (1, 2)";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("test", [tree], new CompilationOptions(OutputKind.ConsoleApplication))
            .AddReferences(TestMetadataReferences.Default);

        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.CannotConvertFromTypeToType, diagnostic.Descriptor);
    }
}
