using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Macros.Tests;

public sealed partial class TokenTreeMacroContextTests
{
    [Fact]
    public void GetTypeInfo_ResolvesParsedExpressionInInvocationScope()
    {
        var context = CreateContextWithLocal("count");
        var expression = context.ParseExpression();

        var info = context.GetTypeInfo(expression);

        Assert.Equal(SpecialType.System_Int32, info.Type?.SpecialType);
    }

    [Fact]
    public void GetSymbolInfo_ResolvesParsedExpressionInInvocationScope()
    {
        var context = CreateContextWithLocal("count");
        var expression = context.ParseExpression();

        var info = context.GetSymbolInfo(expression);

        var local = Assert.IsAssignableFrom<LocalSymbol>(info.Symbol);
        Assert.Equal("count", local.Name);
        Assert.Equal(SpecialType.System_Int32, local.Type.SpecialType);
    }

    [Fact, Trait("Target", "Shared")]
    public void ParsedCompoundExpressionBindsAtInvocationAndKeepsArgumentValidation()
    {
        var context = CreateContextWithLocal("count + 1");
        var expression = context.ParseExpression();
        var info = context.GetTypeInfo(expression);
        Assert.NotEqual(TypeKind.Error, info.Type?.TypeKind);
        Assert.Equal(SpecialType.System_Int32, info.Type?.SpecialType);
        Assert.Same(info.Type, info.ConvertedType);

        var error = Assert.Throws<ArgumentException>(() => context.SemanticModel.GetMacroArgumentType(expression));
        Assert.Equal("expression", error.ParamName);
    }

    [Fact, Trait("Target", "DotNet")]
    public void ParsedCompoundExpressionResolvesMemberOnCallerLocal()
    {
        var context = CreateContextWithLocal("count.ToString()");
        var expression = context.ParseExpression();
        var method = Assert.IsAssignableFrom<MethodSymbol>(context.GetSymbolInfo(expression).Symbol);
        Assert.Equal("ToString", method.Name);
        Assert.Equal(SpecialType.System_String, context.GetTypeInfo(expression).Type?.SpecialType);
    }

    private static TokenTreeMacroContext CreateContextWithLocal(string body)
    {
        var tree = SyntaxTree.ParseText($$"""
            func Main() {
                let count = 42
                probe! { {{body}} }
            }
            """);
        var compilation = Compilation.Create(
                "MacroFragmentSemantics",
                new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default)
            .AddSyntaxTrees(tree);
        var invocation = tree.GetRoot()
            .DescendantNodes()
            .OfType<FreestandingMacroExpressionSyntax>()
            .Single();

        return new TokenTreeMacroContext(
            compilation,
            compilation.GetSemanticModel(tree),
            invocation);
    }

}
