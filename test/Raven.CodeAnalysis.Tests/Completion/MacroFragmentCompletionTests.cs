using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class MacroFragmentCompletionTests
{
    [Theory]
    [InlineData(MacroFragmentKind.Expression, "mes|")]
    [InlineData(MacroFragmentKind.Statement, "mes|")]
    [InlineData(MacroFragmentKind.Block, "mes|")]
    [InlineData(MacroFragmentKind.Type, "Wid|")]
    [InlineData(MacroFragmentKind.Pattern, "mes|")]
    [InlineData(MacroFragmentKind.MemberDeclaration, "class Nested(val item: Wid|) {}")]
    public void FindsTokenInAuthoredCoordinates(MacroFragmentKind kind, string fragment)
    {
        var (model, token, position) = Prepare("outer!{ " + fragment + " }", kind);
        Assert.True(MacroFragmentCompletion.TryGetToken(token, model, position, default,
            out var result, out var invocation, out var context, out var locals));
        Assert.IsType<FreestandingMacroExpressionSyntax>(invocation);
        Assert.Same(invocation, context);
        Assert.Equal(new TextSpan(position - 3, 3), result.Span);
        Assert.Equal(fragment.Substring(fragment.IndexOf('|') - 3, 3), result.ValueText);
        Assert.Equal(["shadow", "outerOnly"], locals.Select(local => local.Name));
    }

    [Fact]
    public void InnerLocalShadowsOuterWithoutReordering()
    {
        var (model, token, position) = Prepare("outer!{ inner!{ sha| } }", MacroFragmentKind.Block);
        Assert.True(MacroFragmentCompletion.TryGetToken(token, model, position, default,
            out var result, out var invocation, out var context, out var locals));
        Assert.Same(invocation, context);
        Assert.Equal("sha", result.ValueText);
        Assert.Equal(position, result.Span.End);
        Assert.Equal(["shadow", "outerOnly", "innerOnly"], locals.Select(local => local.Name));
        Assert.Equal(SpecialType.System_String, locals[0].Type.SpecialType);
        Assert.Equal(SpecialType.System_Int32, locals[1].Type.SpecialType);
    }

    [Theory]
    [InlineData("outer!{ emptyScope!{ sha| } }", "outerOnly")]
    [InlineData("emptyScope!{ inner!{ sha| } }", "innerOnly")]
    public void EmptyScopeLeavesOtherLocalsIntact(string expression, string expectedName)
    {
        var (model, token, position) = Prepare(expression, MacroFragmentKind.Block);
        Assert.True(MacroFragmentCompletion.TryGetToken(token, model, position, default,
            out var result, out _, out _, out var locals));
        Assert.Equal("sha", result.ValueText);
        Assert.Equal(["shadow", expectedName], locals.Select(local => local.Name));
    }

    [Fact]
    public void NestedDslRetainsAuthoredResolutionContext()
    {
        var (model, token, position) = Prepare("outer!{ unknown!{ <Wid| } }", MacroFragmentKind.Block);
        Assert.False(MacroFragmentCompletion.TryGetToken(token, model, position, default,
            out _, out var invocation, out var context, out _));
        Assert.StartsWith("unknown!", invocation!.ToString());
        Assert.StartsWith("outer!", context!.ToString());
    }

    [Fact]
    public void PlainExpressionHasNoMacroContext()
    {
        var (model, token, position) = Prepare("mes|", MacroFragmentKind.Expression);
        Assert.False(MacroFragmentCompletion.TryGetToken(token, model, position, default,
            out _, out var invocation, out var context, out var locals));
        Assert.Null(invocation);
        Assert.Null(context);
        Assert.True(locals.IsEmpty);
    }

    [Fact]
    public void CanceledRequestDoesNotParseAFragment()
    {
        var (model, token, position) = Prepare("outer!{ mes| }", MacroFragmentKind.Expression);
        Assert.ThrowsAny<OperationCanceledException>(() => MacroFragmentCompletion.TryGetToken(
            token, model, position, new CancellationToken(true), out _, out _, out _, out _));
    }

    private static (SemanticModel Model, SyntaxToken Token, int Position) Prepare(string expression, MacroFragmentKind kind)
    {
        var source = "class Host { func Test() { let value = " + expression + " } }";
        var position = source.IndexOf('|');
        var tree = SyntaxTree.ParseText(source.Remove(position, 1));
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddMacroReferences(new MacroReference(new Fragment("outer", kind)),
                new MacroReference(new Fragment("inner", MacroFragmentKind.Expression)),
                new MacroReference(new Fragment("emptyScope", MacroFragmentKind.Block)));
        return (compilation.GetSemanticModel(tree), tree.GetRoot().FindToken(position - 1), position);
    }

    private sealed class Fragment(string name, MacroFragmentKind kind) : IMacroDefinition, IMacroFragmentProvider
    {
        public string Namespace => string.Empty;
        public string Name => name;

        public FreestandingMacroExpansionResult Expand(TokenTreeMacroContext context)
            => FreestandingMacroExpansionResult.Empty;

        public ImmutableArray<MacroFragmentRegion> GetFragmentRegions(TokenTreeMacroContext context)
        {
            if (name == "emptyScope")
                return [context.CreateFragmentRegion(kind, new TextSpan(0, context.BodySpan.Length))];

            var type = context.Compilation.GetSpecialType(name == "outer" ? SpecialType.System_Int32 : SpecialType.System_String);
            return [context.CreateFragmentRegion(kind, new TextSpan(0, context.BodySpan.Length),
                [context.CreateFragmentLocal("shadow", type), context.CreateFragmentLocal(name + "Only", type)])];
        }
    }
}
