using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class MemberModifierBindingTests
{
    [Theory]
    [InlineData("abstract func Read() -> T", "Read")]
    [InlineData("abstract val Value: T { get; }", "Value")]
    [InlineData("abstract val self[index: int]: T { get; }", "Item")]
    [InlineData("abstract event Changed: System.Action;", "Changed")]
    public void AbstractMemberDiagnosticNamesTheGenericOwner(string declaration, string name)
    {
        var tree = SyntaxTree.ParseText($"class Container<T> {{ {declaration} }}");
        var compilation = Compilation.Create("AbstractMember", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Id == "RAV0610"));
        Assert.Equal($"'Container<T>.{name}' is abstract but is contained in non-abstract type 'Container<T>'",
            diagnostic.GetMessage());
    }

    [Theory]
    [InlineData("abstract virtual", "abstract", "virtual")]
    [InlineData("abstract static", "abstract", "static")]
    [InlineData("virtual override", "virtual", "override")]
    public void InvalidModifierPairsPointToTheMember(string modifiers, string first, string second)
    {
        var tree = SyntaxTree.ParseText($"abstract class Container {{ {modifiers} func Read() -> int }}");
        var compilation = Compilation.Create("InvalidModifiers", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Id == "RAV0326"));
        Assert.Equal("Read", tree.GetText().ToString(diagnostic.Location.SourceSpan));
        Assert.Equal($"Member 'Read' cannot be marked both '{first}' and '{second}'", diagnostic.GetMessage());
    }
}
