using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "NeoCLR")]
public sealed class TaggedTemplateBindingTests
{
    [Fact]
    public void NeoCLR_TaggedTemplatePreservesRawCookedAndEmptySegments()
    {
        // Exercise the selected capture path with a source stand-in for the native provider.
        var provider = SyntaxTree.ParseText("""
            module System.Text
            public class TemplateShape {
                public static func Create(parts: string[], raw: string[]) -> TemplateShape => TemplateShape()
            }
            public class TaggedTemplate {
                public static func Bind(shape: TemplateShape, values: object[]) -> TaggedTemplate => TaggedTemplate()
            }
            """);
        var caller = SyntaxTree.ParseText("""
            class Example {
                static func Render() -> string => "a\n${1}${2}"
            }
            """);
        var compilation = Compilation.Create("Capture", [provider, caller], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var syntax = caller.GetRoot().DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();
        var parent = compilation.GetSemanticModel(caller).GetBinder(syntax);
        var binder = new BlockBinder(parent.ContainingSymbol!, parent);
        var target = compilation.GetTypeByMetadataName("System.Text.TaggedTemplate")!;

        var call = Assert.IsType<BoundInvocationExpression>(InterpolationCaptureBinding.Tagged(binder, syntax, target));
        var arguments = call.Arguments.ToArray();
        var site = Assert.IsType<TaggedTemplateSite>(Assert.IsType<BoundLiteralExpression>(arguments[0]).Value);
        Assert.Equal<string>(["a\n", "", ""], site.Segments);
        Assert.Equal<string>(["a\\n", "", ""], site.RawSegments);
        Assert.Equal(2, Assert.IsType<BoundCollectionExpression>(arguments[1]).Elements.Count());
    }
}
