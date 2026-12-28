using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class NamedArgumentTests : CompilationTestBase
{
    [Theory]
    [InlineData("let", false)]
    [InlineData("var", true)]
    public void KnownMethod_ReorderedOutDeclarationUsesNamedParameter(string keyword, bool mutable)
    {
        var tree = SyntaxTree.ParseText($$"""
            class C {
                static func Copy(text: string, out count: int) { count = text.Length }

                static func Test() {
                    Copy(out {{keyword}} count: total, text: "hello")
                }
            }
            """);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var owner = compilation.GetTypeByMetadataName("C")!;
        var method = owner.GetMembers("Copy").OfType<MethodSymbol>().Single();
        var binder = new ArgumentProbe(owner, model.GetBinder(call));
        var arguments = ((PipelineServices)binder).Arguments(call.ArgumentList.Arguments, method, new BoundTypeExpression(owner));
        Assert.NotNull(arguments);
        var output = arguments[0];
        Assert.Equal("count", output.Name);
        Assert.Equal(RefKind.Out, output.RefKind);
        var address = Assert.IsType<BoundAddressOfExpression>(output.Expression);
        var local = Assert.IsType<BoundLocalAccess>(address.Storage).Local;
        Assert.Equal("total", local.Name);
        Assert.Equal(mutable, local.IsMutable);
        Assert.Equal(SpecialType.System_Int32, local.Type.SpecialType);
        Assert.Equal("text", arguments[1].Name);
    }

    [Fact]
    public void OutDeclaration_RebindingUpgradesPlaceholderOnceAndReusesLocal()
    {
        var tree = SyntaxTree.ParseText("class C { static func Test() { Set(out let total) } }");
        var compilation = CreateCompilation(tree);
        var call = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var argument = call.ArgumentList.Arguments[0];
        var binder = new ArgumentProbe(compilation.GetTypeByMetadataName("C")!, compilation.GetSemanticModel(tree).GetBinder(call));
        var operands = (InvocationArgumentServices)binder;
        var conversions = (ArgumentConversionServices)binder;
        var initial = Assert.IsType<BoundAddressOfExpression>(operands.BindArgument(argument, null, RefKind.Out));
        Assert.True(initial.IsUntypedOutDeclaration);
        var integer = compilation.GetSpecialType(SpecialType.System_Int32);
        var typed = Assert.IsType<BoundAddressOfExpression>(conversions.DeclareOut(argument, integer));
        var rebound = Assert.IsType<BoundAddressOfExpression>(operands.BindArgument(argument, null, RefKind.Out));
        Assert.False(typed.IsUntypedOutDeclaration);
        Assert.False(rebound.IsUntypedOutDeclaration);
        Assert.Same(integer, rebound.ReferencedType);
        Assert.Same(typed.Symbol, rebound.Symbol);
        Assert.True(binder.TryGetDeclaredLocal(argument.Expression, out var declared));
        Assert.Same(typed.Symbol, declared);
    }

    private sealed class ArgumentProbe(Symbol owner, Binder parent) : BlockBinder(owner, parent);

    [Fact]
    public void Invocation_WithNamedArguments_BindsToMatchingParameters()
    {
        var source = """
        class C {
            static func sum(x: int, y: int) -> int { x + y }

            static func test() -> int {
                return sum(y: 2, x: 1);
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);

        var invocation = tree
            .GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        var arguments = boundInvocation.Arguments.ToArray();

        Assert.Equal(2, arguments.Length);
        var first = Assert.IsType<BoundLiteralExpression>(arguments[0]);
        var second = Assert.IsType<BoundLiteralExpression>(arguments[1]);
        Assert.Equal(1, first.Value);
        Assert.Equal(2, second.Value);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void Invocation_WithMixedNamedAndPositionalArguments_Binds()
    {
        var source = """
        class C {
            static func combine(a: int, b: int, c: int) -> int { a + b + c }

            static func test() -> int {
                return combine(a: 1, 2, c: 3);
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);

        var invocation = tree
            .GetRoot()
            .DescendantNodes()
            .OfType<InvocationExpressionSyntax>()
            .Single();

        var boundInvocation = Assert.IsType<BoundInvocationExpression>(model.GetBoundNode(invocation));
        var arguments = boundInvocation.Arguments.ToArray();

        Assert.Equal(3, arguments.Length);
        var values = arguments
            .Select(a => Assert.IsType<BoundLiteralExpression>(a).Value)
            .ToArray();
        Assert.Equal(new object[] { 1, 2, 3 }, values);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void Invocation_WithOutOfOrderPositionalAfterNamed_ReportsDiagnostic()
    {
        var source = """
        class C {
            static func combine(a: int, b: int, c: int) -> int { a + b + c }

            static func test() -> int {
                return combine(c: 3, 1, b: 2);
            }
        }
        """;

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree);

        var diagnostic = Assert.Single(compilation.GetDiagnostics());
        Assert.Equal(CompilerDiagnostics.NoOverloadForMethod, diagnostic.Descriptor);
    }
}
