using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ExtensionPropertySemanticTests : CompilationTestBase
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNetAsyncExtensionGetterUsesDeclaredTaskType()
    {
        var (compilation, tree) = CreateCompilation("""
            import System.Threading.Tasks.*

            extension Values<T> for T[] {
                val CountAsync: Task<int> {
                    async get => await Task.FromResult(1)
                }
            }
            """);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var property = Assert.IsAssignableFrom<PropertySymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration));
        var getter = Assert.IsAssignableFrom<MethodSymbol>(property.GetMethod);
        Assert.True(getter.IsAsync);
        Assert.Equal("Task", getter.ReturnType.Name);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("val First: T => self[0]")]
    [InlineData("var First: T { get => self[0]; set => self[0] = value }")]
    public void GenericExtensionAccessorsOwnTheirSignatures(string member)
    {
        var (compilation, tree) = CreateCompilation("extension Values<T> for T[] { " + member + " }");
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        var property = Assert.IsAssignableFrom<PropertySymbol>(compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration));
        var getter = Assert.IsAssignableFrom<MethodSymbol>(property.GetMethod);
        var item = Assert.Single(getter.TypeParameters);
        Assert.Same(item, getter.ReturnType);
        Assert.Same(item, Assert.IsAssignableFrom<ArrayTypeSymbol>(Assert.Single(getter.Parameters).Type).ElementType);
        if (declaration.AccessorList is not null)
        {
            var setter = Assert.IsAssignableFrom<MethodSymbol>(property.SetMethod);
            var setterItem = Assert.Single(setter.TypeParameters);
            Assert.NotSame(item, setterItem);
            Assert.Same(setterItem, Assert.IsAssignableFrom<ArrayTypeSymbol>(setter.Parameters[0].Type).ElementType);
            Assert.Same(setterItem, setter.Parameters[1].Type);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void TupleReceiverPreservesNamesAndAccessorOwnedParameters(bool diagnosticsFirst)
    {
        var (compilation, tree) = CreateCompilation("""
            extension Pair<T> for (first: int, second: T) {
                val Number: int { get => 1 }
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var property = Assert.IsAssignableFrom<PropertySymbol>(model.GetDeclaredSymbol(declaration));
        var getter = Assert.IsAssignableFrom<MethodSymbol>(property.GetMethod);
        var parameter = Assert.Single(getter.TypeParameters);
        var receiver = Assert.IsAssignableFrom<TupleTypeSymbol>(Assert.Single(getter.Parameters).Type);
        Assert.Equal(["first", "second"], receiver.TupleElements.Select(element => element.Name));
        Assert.Same(getter, parameter.ContainingSymbol);
        Assert.Same(parameter, receiver.TupleElements[1].Type);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void ExtensionProperty_AccessingReceiverMember_DoesNotInspectIncompleteSynthesizedProperty()
    {
        const string source = """
import System.Collections.Generic.*

let items = List<int>()
items.CountPlusOne = 5
let value = items.CountPlusOne

extension ListExtensions for List<int> {
    var CountPlusOne: int {
        get => self.Count + 1
        set => self.Add(value)
    }
}
""";

        var (compilation, _) = CreateCompilation(source);

        var exception = Record.Exception(() => compilation.GetDiagnostics());

        Assert.Null(exception);
        Assert.Empty(compilation.GetDiagnostics());
    }

    [Fact]
    public void MemberAccess_OnValueTypeReceiver_BindsToExtensionProperty()
    {
        const string source = """
extension IntExtensions for int {
    val IsZero: bool {
        get { return self == 0; }
    }
}

let value = 0
let isZero = value.IsZero
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();

        var diagnostics = compilation.GetDiagnostics();
        Assert.True(diagnostics.IsEmpty, string.Join(Environment.NewLine, diagnostics.Select(d => d.ToString())));

        var model = compilation.GetSemanticModel(tree);
        var memberAccess = GetMemberAccess(tree, "IsZero");

        var bound = model.GetBoundNode(memberAccess);
        var extensionMemberName = bound switch
        {
            BoundMemberAccessExpression access => access.Member.Name,
            BoundInvocationExpression invocation => invocation.Method.Name,
            _ => throw new InvalidOperationException($"Unexpected bound node type: {bound?.GetType().Name ?? "<null>"}")
        };
        Assert.Contains("IsZero", extensionMemberName, StringComparison.Ordinal);

        var symbolInfo = model.GetSymbolInfo(memberAccess);
        var selectedSymbol = Assert.IsAssignableFrom<Symbol>(symbolInfo.Symbol);
        Assert.Contains("IsZero", selectedSymbol.Name, StringComparison.Ordinal);
    }

    private static MemberAccessExpressionSyntax GetMemberAccess(SyntaxTree tree, string memberName)
    {
        return tree
            .GetRoot()
            .DescendantNodes()
            .OfType<MemberAccessExpressionSyntax>()
            .Single(node => node.Name.Identifier.Text == memberName);
    }
}
