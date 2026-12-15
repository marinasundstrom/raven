using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "Shared")]
public sealed class NodeInterestSymbolDescriptorTests
{
    [Fact]
    public void ParameterSyntaxOnlyRestoresTheConstructorParameter()
    {
        var tree = SyntaxTree.ParseText("class User(val Name: string)");
        var declaration = tree.GetRoot().DescendantNodes().OfType<ParameterSyntax>().Single();
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "Name");
        var property = Make<PropertySymbol>(SymbolKind.Property, "Name");
        var field = Make<FieldSymbol>(SymbolKind.Field, "Name");
        foreach (var symbol in new Symbol[] { parameter, property, field })
            Set(symbol, "get_DeclaringSyntaxReferences", ImmutableArray.Create(declaration.GetReference()));

        Assert.False(NodeInterestSymbolDescriptor.TryCreate(tree, property, out _));
        Assert.False(NodeInterestSymbolDescriptor.TryCreate(tree, field, out _));
        Assert.True(NodeInterestSymbolDescriptor.TryCreate(tree, parameter, out var descriptor));
        Assert.Equal(declaration, descriptor.FindDeclaration(tree));
        Assert.Null(descriptor.FindDeclaration(SyntaxTree.ParseText("class User {}")));
    }

    [Fact]
    public void UsesTheReferenceInTheQueriedTree()
    {
        var first = SyntaxTree.ParseText("class User(val Name: string)");
        var second = SyntaxTree.ParseText("class AnotherUser(val Name: string)");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "Name");
        var declaration = second.GetRoot().DescendantNodes().OfType<ParameterSyntax>().Single();
        Set(parameter, "get_DeclaringSyntaxReferences", ImmutableArray.Create(
            first.GetRoot().DescendantNodes().OfType<ParameterSyntax>().Single().GetReference(),
            declaration.GetReference()));

        Assert.True(NodeInterestSymbolDescriptor.TryCreate(second, parameter, out var descriptor));
        Assert.Equal(declaration.Span, descriptor.ReferencedSpan);
        Assert.Equal(declaration.Kind, descriptor.ReferencedKind);
        Assert.False(NodeInterestSymbolDescriptor.TryCreate(SyntaxTree.ParseText(""), parameter, out _));
    }

    [Fact]
    public void FunctionExpressionParametersAndTheirDeclaratorsRequireFreshBinding()
    {
        var tree = SyntaxTree.ParseText("let transform = func(value: int) => value");
        var root = tree.GetRoot();
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        var local = Make<LocalSymbol>(SymbolKind.Local, "transform");
        Set(parameter, "get_DeclaringSyntaxReferences", ImmutableArray.Create(root.DescendantNodes().OfType<ParameterSyntax>().Single().GetReference()));
        Set(local, "get_DeclaringSyntaxReferences", ImmutableArray.Create(root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().GetReference()));
        Assert.False(NodeInterestSymbolDescriptor.TryCreate(tree, parameter, out _));
        Assert.False(NodeInterestSymbolDescriptor.TryCreate(tree, local, out _));
    }
}
