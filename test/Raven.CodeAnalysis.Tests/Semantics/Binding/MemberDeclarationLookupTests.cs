using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class MemberDeclarationLookupTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NestedMemberTypesKeepTheirOwnerAcrossDeclarationQueries(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Box {
                enum Code : byte { First, Second }
                union Payload(int | string)
                delegate Handler(value: int) -> unit
            }
            """);
        var compilation = Compilation.Create("NestedMembers", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var declaration = tree.GetRoot().Members.OfType<ClassDeclarationSyntax>().Single();
        var members = declaration.Members.Select(m => Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(m))).ToArray();
        var owner = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        Assert.All(members, member =>
        {
            Assert.Same(owner, member.ContainingType);
            Assert.Same(member, Assert.Single(owner.GetMembers(member.Name).OfType<NamedTypeSymbol>()));
        });
        Assert.Equal(SpecialType.System_Byte, members[0].EnumUnderlyingType!.SpecialType);
        Assert.Single(members[0].GetMembers("Second").OfType<FieldSymbol>());
        Assert.Equal(2, Assert.IsAssignableFrom<UnionSymbol>(members[1]).Variants.Length);
        Assert.Single(members[2].GetMembers("Invoke").OfType<MethodSymbol>());
    }

    [Theory]
    [InlineData("init() {}", MethodKind.Constructor)]
    [InlineData("static init() {}", MethodKind.StaticConstructor)]
    [InlineData("init {}", MethodKind.Constructor)]
    [InlineData("static init {}", MethodKind.StaticConstructor)]
    [InlineData("finally {}", MethodKind.Destructor)]
    [InlineData("static func +(left: Box, right: int) -> Box => left", MethodKind.UserDefinedOperator)]
    [InlineData("static func implicit(value: Box) -> string => \"box\"", MethodKind.Conversion)]
    public void MemberBinderFindsTheDeclaredMethod(string source, MethodKind kind)
    {
        var (model, declaration, binder) = Bind($"class Box {{ {source} }}");
        var member = Assert.Single(declaration.Members);
        var method = Assert.IsAssignableFrom<MethodSymbol>(binder.BindDeclaredSymbol(member));
        Assert.Equal(kind, method.MethodKind);
        Assert.Same(model.GetDeclaredSymbol(member), method);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OverloadedIndexerAccessorsKeepTheirOwningSymbols(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("""
            class Box {
                val self[index: int]: int { get => index }
                var self[index: string]: string {
                    get => index
                    set {}
                }
            }
            """);
        var compilation = Compilation.Create("IndexerIdentity", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);

        var indexers = tree.GetRoot().DescendantNodes().OfType<IndexerDeclarationSyntax>().ToArray();
        Assert.Equal(2, indexers.Length);
        foreach (var syntax in indexers)
        {
            var accessors = syntax.AccessorList!.Accessors;
            var getter = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(accessors[0]));
            var property = Assert.IsAssignableFrom<PropertySymbol>(model.GetDeclaredSymbol(syntax));
            Assert.Same(property.GetMethod, getter);
            if (accessors.Count == 2)
                Assert.Same(property.SetMethod, model.GetDeclaredSymbol(accessors[1]));
            Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
            Assert.Same(getter, model.GetDeclaredSymbol(accessors[0]));
        }
    }

    [Fact]
    public void InitAccessorLookupReturnsThePropertyWriter()
    {
        var (model, declaration, _) = Bind("class Box { val Value: int { init; } }");
        var property = Assert.IsType<PropertyDeclarationSyntax>(Assert.Single(declaration.Members));
        var symbol = Assert.IsAssignableFrom<PropertySymbol>(model.GetDeclaredSymbol(property));
        var accessor = Assert.Single(property.AccessorList!.Accessors);
        Assert.Equal(MethodKind.InitOnly, symbol.SetMethod?.MethodKind);
        Assert.Same(symbol.SetMethod, new DeclaredSymbolLookup(model).Lookup(accessor));
        Assert.Same(symbol.SetMethod, model.GetDeclaredSymbol(accessor));
    }

    [Fact]
    public void OverloadsAndAccessorsResolveByDeclaration()
    {
        var (model, declaration, binder) = Bind("""
            class Box {
                field storage: int = 0
                func Read(index: int) -> int => index
                func Read(index: string) -> string => index
                var Value: int { get => storage; set => storage = value }
                val self[index: int]: int { get => index }
                event Changed: System.Action {
                    add {}
                    remove {}
                }
            }
            """);
        var nodes = declaration.DescendantNodes().Where(node => node is MethodDeclarationSyntax
            or PropertyDeclarationSyntax or IndexerDeclarationSyntax or EventDeclarationSyntax
            or AccessorDeclarationSyntax or VariableDeclaratorSyntax).ToArray();
        Assert.Equal(11, nodes.Length);
        foreach (var node in nodes)
        {
            var symbol = binder.BindDeclaredSymbol(node);
            Assert.NotNull(symbol);
            Assert.Same(model.GetDeclaredSymbol(node), symbol);
        }
    }

    private static (SemanticModel, ClassDeclarationSyntax, TypeMemberBinder) Bind(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("MemberLookup", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var declaration = Assert.Single(tree.GetRoot().Members.OfType<ClassDeclarationSyntax>());
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        return (model, declaration, new TypeMemberBinder(model.GetBinder(declaration), type));
    }
}
