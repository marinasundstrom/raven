using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NullableValueMemberTests
{
    [Theory]
    [InlineData("Read(value) == null", false)]
    [InlineData("null == Read(value)", false)]
    [InlineData("Read(value) != null", true)]
    [InlineData("null != Read(value)", true)]
    public void NullableStructComparedWithNullEvaluatesOnce(string expression, bool present)
    {
        var tree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Text.*

            class Probe {
                static var Calls: int = 0

                static func Read(value: TextSpan?) -> TextSpan? {
                    Calls = Calls + 1
                    return value
                }

                static func Compare(value: TextSpan?) -> bool => {{expression}}
            }
            """);
        var compilation = Compilation.Create("NullableStructComparison", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(Raven.CodeAnalysis.Text.TextSpan).Assembly.Location)],
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        var compare = probe.GetMethod("Compare")!;
        Assert.Equal(present, compare.Invoke(null, [new Raven.CodeAnalysis.Text.TextSpan(10, 3)]));
        Assert.Equal(!present, compare.Invoke(null, [null]));
        Assert.Equal(2, probe.GetProperty("Calls")!.GetValue(null));
    }

    [Fact]
    public void NullableSpecialType_ResolvesGenericDefinition()
    {
        var compilation = Compilation.Create("NullableDefinition", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var definition = compilation.GetSpecialType(SpecialType.System_Nullable_T);
        Assert.Equal(1, definition.Arity);
        Assert.Equal(SpecialType.System_Nullable_T, definition.SpecialType);
    }

    [Theory]
    [InlineData(true, true, "==")]
    [InlineData(true, true, "!=")]
    [InlineData(true, false, "==")]
    [InlineData(false, true, "!=")]
    public void LiftedEqualityEvaluatesOperandsOnceInOrder(bool nullableLeft, bool nullableRight, string op)
    {
        var leftType = nullableLeft ? "TextSpan?" : "TextSpan";
        var rightType = nullableRight ? "TextSpan?" : "TextSpan";
        var tree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Text.*

            class Probe {
                static var Trace: int = 0

                static func Left(value: {{leftType}}) -> {{leftType}} {
                    Trace = Trace * 10 + 1
                    return value
                }

                static func Right(value: {{rightType}}) -> {{rightType}} {
                    Trace = Trace * 10 + 2
                    return value
                }

                static func Compare(left: {{leftType}}, right: {{rightType}}) -> bool {
                    Trace = 0
                    return Left(left) {{op}} Right(right)
                }
            }
            """);
        var compilation = Compilation.Create("LiftedEffects", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(Raven.CodeAnalysis.Text.TextSpan).Assembly.Location)],
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var probe = loaded.Assembly.GetType("Probe")!;
        var compare = probe.GetMethod("Compare")!;
        var value = new Raven.CodeAnalysis.Text.TextSpan(10, 3);
        Check(value, value);
        if (nullableLeft)
            Check(null, value);
        if (nullableRight)
            Check(value, null);
        if (nullableLeft && nullableRight)
            Check(null, null);

        void Check(Raven.CodeAnalysis.Text.TextSpan? left, Raven.CodeAnalysis.Text.TextSpan? right)
        {
            Assert.Equal(op == "==" ? left == right : left != right, compare.Invoke(null, [left, right]));
            Assert.Equal(12, probe.GetProperty("Trace")!.GetValue(null));
        }
    }

    [Theory]
    [InlineData("left == right", true, false)]
    [InlineData("left != right", false, true)]
    [InlineData("right == left", true, false)]
    [InlineData("right != left", false, true)]
    public void LiftedStructEquality_ExecutesForPresentAndAbsentValues(string expression, bool equal, bool unequal)
    {
        var tree = SyntaxTree.ParseText($$"""
            import Raven.CodeAnalysis.Text.*
            import System.*
            class Candidate(val DeclarationSpan: TextSpan?)
            class Probe {
                static func Compare(left: TextSpan?, right: TextSpan) -> bool {
                    let compare: Func<Candidate, bool> = (candidate) => {{expression.Replace("left", "candidate.DeclarationSpan")}}
                    return compare(Candidate(left))
                }
            }
            """);
        var compilation = Compilation.Create("LiftedStructEquality", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(Raven.CodeAnalysis.Text.TextSpan).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Compare")!;
        var value = new Raven.CodeAnalysis.Text.TextSpan(10, 3);
        Assert.Equal(equal, method.Invoke(null, new object?[] { value, value }));
        Assert.Equal(unequal, method.Invoke(null, new object?[] { new Raven.CodeAnalysis.Text.TextSpan(11, 3), value }));
        Assert.Equal(unequal, method.Invoke(null, new object?[] { null, value }));
    }

    [Theory]
    [InlineData("GetValueOrDefault()", 0)]
    [InlineData("GetValueOrDefault(7)", 7)]
    public void NullableRuntimeMethods_ExecuteForPresentAndAbsentValues(string call, int absent)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe { static func Read(value: int?) -> int => value.{{call}} }
            """);
        var compilation = Compilation.Create("NullableMembers", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var method = loaded.Assembly.GetType("Probe")!.GetMethod("Read")!;
        Assert.Equal(absent, method.Invoke(null, new object?[] { null }));
        Assert.Equal(42, method.Invoke(null, new object?[] { 42 }));
    }

    [Fact]
    public void NullableRuntimeProperties_ExecuteOnTheWrapper()
    {
        var tree = SyntaxTree.ParseText("""
            class Probe {
                static func Present(value: int?) -> bool => value.HasValue
                static func Read(value: int?) -> int => value.Value
            }
            """);
        var compilation = Compilation.Create("NullableProperties", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var type = loaded.Assembly.GetType("Probe")!;
        Assert.Equal(false, type.GetMethod("Present")!.Invoke(null, new object?[] { null }));
        Assert.Equal(true, type.GetMethod("Present")!.Invoke(null, new object?[] { 42 }));
        Assert.Equal(42, type.GetMethod("Read")!.Invoke(null, new object?[] { 42 }));
        var failure = Assert.Throws<System.Reflection.TargetInvocationException>(() => type.GetMethod("Read")!.Invoke(null, new object?[] { null }));
        Assert.IsType<InvalidOperationException>(failure.InnerException);
    }
    [Theory]
    [InlineData("GetValueOrDefault()", "GetValueOrDefault")]
    [InlineData("HasValue", "HasValue")]
    public void NullableMembers_ResolveThroughColdSemanticQueries(string expression, string name)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe { static func Read(value: int?) => value.{{expression}} }
            """);
        var compilation = Compilation.Create("NullableSymbols", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var member = tree.GetRoot().DescendantNodes().OfType<MemberAccessExpressionSyntax>().Single();
        var model = compilation.GetSemanticModel(tree);
        var symbol = model.GetSymbolInfo(member).Symbol;
        Assert.NotNull(symbol);
        Assert.Equal(name, symbol.Name);
        Assert.Equal(SpecialType.System_Nullable_T, symbol.ContainingType!.SpecialType);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void NullableSourceStruct_DefaultValuePreservesValueSemantics()
    {
        var tree = SyntaxTree.ParseText("""
            struct Item<T> { public var Number: int }
            class Probe {
                static func Read<T>(value: Item<T>?) -> int => value.GetValueOrDefault().Number
            }
            """);
        var compilation = Compilation.Create("NullableStruct", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(0, loaded.Assembly.GetType("Probe")!.GetMethod("Read")!.MakeGenericMethod(typeof(string)).Invoke(null, new object?[] { null }));
    }

    [Theory]
    [InlineData("int?", "CompareTo(1)")]
    [InlineData("string?", "Length")]
    public void NullableContainedMembers_StillRequireUnwrapping(string type, string expression)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Probe { static func Read(value: {{type}}) => value.{{expression}} }
            """);
        var compilation = Compilation.Create("NullableContainedMembers", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0402");
    }

}
