using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class DefaultConstructorSynthesisTests
{
    [Fact]
    public void OnlyDeclaredConstructorsOwnDocumentation()
    {
        var tree = SyntaxTree.ParseText("""
            /// Type summary
            public class Widget {
                static field count: int = 1
            }
            public class Explicit {
                /// Constructor summary
                public init() {}
            }
            """, new ParseOptions { DocumentationMode = true, DocumentationFormat = DocumentationFormat.Markdown });
        var compilation = Compilation.Create("Constructors", [tree],
            TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
                .Select(MetadataReference.CreateFromFile).ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        compilation.EnsureSourceDeclarationsComplete();

        var type = compilation.GetTypeByMetadataName("Widget")!;
        foreach (var name in new[] { ".ctor", ".cctor" })
        {
            var method = Assert.Single(type.GetMembers(name).OfType<MethodSymbol>());
            Assert.True(method.IsImplicitlyDeclared);
            Assert.Null(method.GetDocumentationComment());
            Assert.Same(tree, Assert.Single(method.DeclaringSyntaxReferences).SyntaxTree);
        }

        var declared = Assert.Single(compilation.GetTypeByMetadataName("Explicit")!.Constructors);
        Assert.False(declared.IsImplicitlyDeclared);
        Assert.Contains("Constructor summary", declared.GetDocumentationComment()!.Content);
    }

    [Theory]
    [InlineData("partial class C { static init() {} }", true)]
    [InlineData("partial class C { init(value: int) {} }", false)]
    [InlineData("partial class C(value: int) {}", false)]
    [InlineData("partial class C { init {} }", false)]
    public void AllPartsDecideWhetherToSupplyAnInstanceConstructor(string part, bool expected)
    {
        var trees = new[] { SyntaxTree.ParseText("partial class C {}"), SyntaxTree.ParseText(part) };
        foreach (var order in new[] { trees, trees.Reverse().ToArray() })
        {
            var services = new Services();
            var compilation = Compilation.Create("Test", order);
            compilation.EnsureDefaultConstructorsDeclared(services);
            compilation.EnsureDefaultConstructorsDeclared(services);
            var type = services.Types["C"];
            if (!expected)
            {
                Assert.Empty(type.Constructors);
                Assert.Equal(0, services.UnitRequests);
                continue;
            }

            var constructor = Assert.Single(type.Constructors);
            Assert.True(constructor.IsImplicitlyDeclared);
            Assert.False(constructor.IsStatic);
            Assert.Same(type, constructor.ContainingType);
            Assert.Same(services.Unit, constructor.ReturnType);
            Assert.Equal(Accessibility.Public, constructor.DeclaredAccessibility);
            Assert.Empty(constructor.Parameters);
            Assert.Same(order[0], Assert.Single(constructor.DeclaringSyntaxReferences).SyntaxTree);
            Assert.Equal(1, services.UnitRequests);
        }
    }

    [Theory]
    [InlineData("struct C(value: int) {}")]
    [InlineData("record struct C(Value: int) {}")]
    [InlineData("struct C { init(value: int) {} }")]
    public void ParameterizedStructGetsOneZeroInitializingConstructor(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var services = new Services(TypeKind.Struct);
        var compilation = Compilation.Create("Test", [tree]);
        compilation.EnsureDefaultConstructorsDeclared(services);
        compilation.EnsureDefaultConstructorsDeclared(services);
        var constructor = Assert.Single(services.Types["C"].Constructors);
        Assert.IsType<SynthesizedDefaultValueTypeConstructorSymbol>(constructor);
        Assert.True(constructor.IsImplicitlyDeclared);
        Assert.Empty(constructor.Parameters);
        Assert.Same(services.Unit, constructor.ReturnType);
    }

    [Fact]
    public void SynthesisSharesUnitAcrossTypesAndSkipsStaticTypes()
    {
        var tree = SyntaxTree.ParseText("class A {}\nclass B {}\nstatic class C {}");
        var services = new Services();
        Compilation.Create("Test", [tree]).EnsureDefaultConstructorsDeclared(services);
        Assert.Single(services.Types["A"].Constructors);
        Assert.Single(services.Types["B"].Constructors);
        Assert.Empty(services.Types["C"].Constructors);
        Assert.Equal(1, services.UnitRequests);
    }

    [Fact]
    public void SignaturePassDoesNotRequestCompletionForPrimaryConstructorMembers()
    {
        var tree = SyntaxTree.ParseText("struct C(value: int) {}");
        var node = Assert.Single(tree.GetRoot().DescendantNodes().OfType<StructDeclarationSyntax>());
        var services = new Services(TypeKind.Struct);
        var declarations = Make<SourceTypeDeclarationServices>(SymbolKind.Namespace, "Services");
        var requests = 0;
        Set(declarations, "EnsureSourceDeclarationsComplete", (Func<object?[]?, object?>)(_ =>
        {
            requests++;
            return null;
        }));
        Set(declarations, "GetSourceTypeSpecialType", SpecialType.None);
        var type = new PrimaryType(services.Assembly, node, declarations);
        services.Types.Add("C", type);

        Compilation.Create("Test", [tree]).EnsureDefaultConstructorsDeclared(services);
        Assert.Equal(0, requests);
        Assert.Single(type.GetDeclaredMembersWithoutEnsuring(".ctor"));
        _ = type.GetMembers();
        Assert.Equal(1, requests);
    }

    private sealed class PrimaryType(AssemblySymbol owner, SyntaxNode node, SourceDeclarationServices declarations)
        : SourceNamedTypeSymbol("C", null, TypeKind.Struct, owner, null, null,
            [node.GetLocation()], [node.GetReference()]), SourceDeclarationServiceProvider
    {
        public SourceDeclarationServices DeclarationServices => declarations;
    }

    private sealed class Services(TypeKind kind = TypeKind.Class) : DefaultConstructorServices, DefaultConstructorModel
    {
        public AssemblySymbol Assembly { get; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Test");
        public RuntimeUnitContract? RuntimeUnitContract => null;
        public NamedTypeSymbol? ResolveRuntimeUnitType() => null;
        public NamedTypeSymbol Unit { get; } = Named("Core", "Unit");
        public Dictionary<string, SourceNamedTypeSymbol> Types { get; } = [];
        public int UnitRequests { get; private set; }

        public NamedTypeSymbol GetSpecialType(SpecialType specialType)
        {
            Assert.Equal(SpecialType.System_Unit, specialType);
            UnitRequests++;
            return Unit;
        }

        public DefaultConstructorModel GetConstructorModel(SyntaxTree tree) => this;

        public SourceNamedTypeSymbol GetDeclaredTypeSymbolForDeclaration(SyntaxNode node)
        {
            var declaration = Assert.IsAssignableFrom<TypeDeclarationSyntax>(node);
            var name = declaration.Identifier.ValueText;
            if (!Types.TryGetValue(name, out var type))
            {
                type = new SourceNamedTypeSymbol(name, null, kind, Assembly, null, null,
                    [node.GetLocation()], [node.GetReference()],
                    isStatic: declaration.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword));
                Types.Add(name, type);
            }

            return type;
        }
    }
}
