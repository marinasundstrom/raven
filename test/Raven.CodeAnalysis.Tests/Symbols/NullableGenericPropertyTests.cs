using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class NullableGenericPropertyTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("SortedSet<int>", "values.Min!", 4)]
    [InlineData("SortedSet<DateTime>", "values.Min!.Day", 17)]
    [InlineData("SortedSet<string>", "values.Min!.Length", 5)]
    [InlineData("int?", "values!", 9)]
    public void DotNetSuppressionUsesDeclaredStorage(string input, string expression, int expected)
    {
        var source = $$"""
            import System.*
            import System.Collections.Generic.*

            class Probe {
                static func Read(values: {{input}}) -> int => {{expression}}
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("GenericSuppression", [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, d => d.Severity == DiagnosticSeverity.Error);
        Assert.Single(diagnostics, d => d.Id == "RAV0403");
        var operand = tree.GetRoot().DescendantNodes().OfType<PostfixOperatorExpressionSyntax>().Single().Expression;
        var type = compilation.GetSemanticModel(tree).GetTypeInfo(operand).Type!;
        Assert.True(type.IsNullable);
        Assert.Equal(input == "int?" ? NullableAbiProjection.NullableValueType : NullableAbiProjection.AnnotatedUnderlyingType,
            type.GetNullableAbiProjection());

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var method = Assembly.Load(image.ToArray()).GetType("Probe", true)!.GetMethod("Read")!;
        object argument = input switch
        {
            "SortedSet<int>" => new SortedSet<int> { 8, 4 },
            "SortedSet<DateTime>" => new SortedSet<DateTime> { new(2025, 1, 17) },
            "SortedSet<string>" => new SortedSet<string> { "Raven" },
            _ => 9
        };
        Assert.Equal(expected, method.Invoke(null, [argument]));
        if (input == "int?")
            Assert.IsType<InvalidOperationException>(Assert.Throws<TargetInvocationException>(() => method.Invoke(null, [null])).InnerException);
    }
}
