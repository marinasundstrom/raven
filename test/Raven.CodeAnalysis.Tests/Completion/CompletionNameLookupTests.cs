using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class CompletionNameLookupTests
{
    [Theory]
    [InlineData("System.Collections.Generic.List<int>", "List", 1)]
    [InlineData("System.Collections.Generic.Dictionary<int, string>", "Dictionary", 2)]
    [InlineData("System.Environment.SpecialFolder", "SpecialFolder", 0)]
    public void QualifiedMetadataLookupAgreesAcrossPaths(string name, string expected, int arity)
    {
        var (lookup, syntax) = Import(name);
        var root = CompletionNameLookup.Root(lookup.Context.Model.Compilation, syntax);
        var contextual = lookup.Resolve(syntax, isImport: true);
        foreach (var symbol in new[] { root, contextual })
        {
            var type = Assert.IsAssignableFrom<NamedTypeSymbol>(symbol);
            Assert.Equal(expected, type.Name);
            Assert.Equal(arity, type.Arity);
        }
    }

    [Theory]
    [InlineData("System<int>")]
    [InlineData("System.Environment<int>")]
    [InlineData("System.Collections.Generic.List<int, string>")]
    public void InvalidGenericNameDoesNotResolveToAnotherArity(string name)
    {
        var (lookup, syntax) = Import(name);
        Assert.Null(CompletionNameLookup.Root(lookup.Context.Model.Compilation, syntax));
        Assert.Null(lookup.Resolve(syntax, isImport: true));
    }

    [Theory]
    [InlineData("class Host<T> { func Run<U>() { T.Me| } }", "Host")]
    [InlineData("class Host<T> { func Run<U>() { U.Me| } }", "Run")]
    public void TypeParameterSearchContinuesPastUnrelatedMethodParameters(string marked, string owner)
    {
        var (lookup, token) = Create(marked);
        var name = Assert.IsAssignableFrom<NameSyntax>(token.GetAncestor<MemberAccessExpressionSyntax>()!.Expression);
        var parameter = Assert.IsAssignableFrom<TypeParameterSymbol>(lookup.Resolve(name, isImport: true));
        Assert.Equal(owner, parameter.ContainingSymbol!.Name);
    }

    [Fact]
    public void ParameterShadowsTypeForOrdinaryMemberAccess()
    {
        var (lookup, token) = Create("class Counter {}\nfunc Run(Counter: string) { Counter.Le| }");
        var name = Assert.IsAssignableFrom<NameSyntax>(token.GetAncestor<MemberAccessExpressionSyntax>()!.Expression);
        Assert.Null(lookup.Resolve(name));
        Assert.Equal(SpecialType.System_String, lookup.Context.Resolve(name).Type!.SpecialType);
    }

    private static (CompletionNameLookup, NameSyntax) Import(string name)
    {
        var (lookup, token) = Create($"import {name}.Me|");
        return (lookup, token.GetAncestor<QualifiedNameSyntax>()!.Left);
    }

    private static (CompletionNameLookup, SyntaxToken) Create(string marked)
    {
        var tree = SyntaxTree.ParseText(marked.Replace("|", ""));
        var compilation = Compilation.Create("test", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var token = CompletionSite.Create(tree, marked.IndexOf('|')).Token;
        var context = token.Parent!;
        var receiver = new CompletionReceiver(model, model.GetBinder(context), context, [], false);
        return (new CompletionNameLookup(receiver), token);
    }
}
