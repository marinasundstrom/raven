using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

public sealed class SourceDeclarationLookupTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("class")]
    [InlineData("interface")]
    public void NestedInterfaceRegistersMemberTypesOnFirstPass(string outerKind)
    {
        var tree = SyntaxTree.ParseText($"{outerKind} Outer {{ interface Contract<T> {{ interface Item {{}} }} }}");
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var outer = Assert.IsAssignableFrom<TypeDeclarationSyntax>(Assert.Single(tree.GetRoot().Members));
        var contract = Assert.IsType<InterfaceDeclarationSyntax>(Assert.Single(outer.Members));
        var item = Assert.IsType<InterfaceDeclarationSyntax>(Assert.Single(contract.Members));

        Assert.True(model.TryDeclareAvailableSourceTypeSymbol(outer, out var owner));
        Assert.True(compilation.TryGetDeclaredTypeSymbol(contract, out var nested));
        Assert.True(compilation.TryGetDeclaredTypeSymbol(item, out var early));
        Assert.Same(owner, nested.ContainingType);
        Assert.Equal(1, nested.Arity);
        Assert.Same(nested, early.ContainingType);

        compilation.EnsureSourceDeclarationsComplete();
        Assert.Same(early, model.GetDeclaredSymbol(item));
        Assert.Same(early, Assert.Single(nested.GetMembers("Item")));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void EnumMemberKeepsDeclarationIdentity(bool nested, bool diagnosticsFirst)
    {
        const string source = "enum Color { Red, Blue }";
        var tree = SyntaxTree.ParseText(nested ? $"class Container {{ {source} }}" : source);
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var declaration = Assert.Single(tree.GetRoot().DescendantNodes().OfType<EnumDeclarationSyntax>());
        if (diagnosticsFirst)
            model.GetDiagnostics();

        var member = declaration.Members[1];
        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetDeclaredSymbol(member));
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(declaration));
        Assert.Same(type, field.ContainingType);
        Assert.Same(field, Assert.Single(type.GetMembers("Blue")));
        model.GetDiagnostics();
        Assert.Same(field, model.GetDeclaredSymbol(member));
        Assert.Same(type, model.GetDeclaredSymbol(declaration));
    }

    [Fact, Trait("Target", "Shared")]
    public void RegisteredTreeWinsEvenWhenPathsCollide()
    {
        var reference = MethodReference();
        var replacement = SyntaxTree.ParseText(Source, path: PathName);
        var compilation = Compilation.Create("Test", [replacement]);
        var lookup = new Lookup(reference.SyntaxTree, replacement);

        Assert.True(compilation.TryResolveSourceDeclaration(lookup, reference, out var syntax, out var model));
        Assert.Same(reference.GetSyntax(), syntax);
        Assert.Same(reference.SyntaxTree, model);
        Assert.Same(reference.SyntaxTree, Assert.Single(lookup.Requests));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void OnlyTheMatchingDocumentGetsAModel(bool reverse)
    {
        var reference = MethodReference();
        var updated = SyntaxTree.ParseText(Source.Replace("old", "new"), path: "FILE.rvn");
        var shorter = SyntaxTree.ParseText("class C {}", path: PathName);
        var trees = reverse ? new[] { updated, shorter } : new[] { shorter, updated };
        var lookup = new Lookup(trees);
        var compilation = Compilation.Create("Test", trees);

        Assert.True(compilation.TryResolveSourceDeclaration(lookup, reference, out var syntax, out var model));
        Assert.Same(updated, model);
        Assert.Same(updated, syntax.SyntaxTree);
        Assert.Equal(reference.Span, syntax.Span);
        Assert.Contains("new", syntax.ToString());
        Assert.Equal(new[] { reference.SyntaxTree, updated }, lookup.Requests);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("none")]
    [InlineData("short")]
    [InlineData("shifted")]
    [InlineData("ambiguous")]
    [InlineData("anonymous")]
    public void UnmatchedReferencesDoNotMaterializeReplacementModels(string scenario)
    {
        var reference = MethodReference(scenario == "anonymous" ? "" : PathName);
        SyntaxTree[] trees = scenario switch
        {
            "none" => [SyntaxTree.ParseText(Source, path: "other.rvn")],
            "short" => [SyntaxTree.ParseText("class C {}", path: PathName)],
            "shifted" => [SyntaxTree.ParseText("  " + Source, path: PathName)],
            "ambiguous" => [SyntaxTree.ParseText(Source, path: PathName), SyntaxTree.ParseText(Source, path: PathName)],
            _ => [SyntaxTree.ParseText(Source, path: "")]
        };
        var lookup = new Lookup(trees);
        Assert.False(Compilation.Create("Test", trees).TryResolveSourceDeclaration(lookup, reference, out var syntax, out var model));
        Assert.Null(syntax);
        Assert.Null(model);
        Assert.Same(reference.SyntaxTree, Assert.Single(lookup.Requests));
    }

    [Fact, Trait("Target", "Shared")]
    public void MatchingSpanWalksBackToTheRequestedKind()
    {
        var tree = SyntaxTree.ParseText("class C {}", path: PathName);
        var reference = tree.GetRoot().GetReference();
        var updated = SyntaxTree.ParseText("class C {}", path: PathName);
        var compilation = Compilation.Create("Test", [updated]);
        Assert.True(compilation.TryResolveSourceDeclaration(new Lookup(updated), reference, out var syntax, out _));
        Assert.IsType<CompilationUnitSyntax>(syntax);
    }

    [Fact, Trait("Target", "Shared")]
    public void UnavailableModelClearsBothOutputs()
    {
        var updated = SyntaxTree.ParseText(Source, path: PathName);
        var compilation = Compilation.Create("Test", [updated]);
        var lookup = new Lookup();
        Assert.False(compilation.TryResolveSourceDeclaration(lookup, MethodReference(), out var syntax, out var model));
        Assert.Null(syntax);
        Assert.Null(model);
        Assert.Equal(2, lookup.Requests.Count);
    }

    [Fact, Trait("Target", "Shared")]
    public void SourceAttributeContextDistinguishesEventsPropertiesAndUnionCases()
    {
        var owner = Make<Symbol>(SymbolKind.Namespace, "Owner");
        var type = Named("Core", "T");
        var property = new SourcePropertySymbol("P", type, owner, null, null, [], []);
        var @event = new SourceEventSymbol("E", type, owner, null, null, [], []);
        var unionCase = Make<UnionCaseTypeSymbol>(SymbolKind.Type, "Case");
        Assert.True(Compilation.GetSourceAttributeContext(property).IsSourceProperty);
        Assert.True(Compilation.GetSourceAttributeContext(@event).IsSourceEvent);
        Assert.True(Compilation.GetSourceAttributeContext(unionCase).IsSourceUnionCase);
        Assert.Equal(default, Compilation.GetSourceAttributeContext(owner));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetDoesNotDeferSourceAttributes()
        => Assert.False(Compilation.Create("Test").UsesDeferredSourceAttributes);

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrDefersSourceAttributesOnlyForSourceCore()
    {
        var options = CompilationOptions.NeoCLR;
        Assert.False(Compilation.Create("Test", options).UsesDeferredSourceAttributes);
        var imports = new MetadataImportOptions("Core", null, null, true).WithNativeMetadata().WithSourceCore();
        Assert.True(Compilation.Create("Core", options.WithMetadataImportOptions(imports)).UsesDeferredSourceAttributes);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("module @match\nclass Item {}", "match", "@match")]
    [InlineData("module `Price models` { class Item {} }", "Price models", "`Price models`")]
    public void NeoClrSourceCoreReusesEscapedModule(string source, string name, string spelling)
    {
        var imports = new MetadataImportOptions("Core", null, null, true).WithNativeMetadata().WithSourceCore();
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Core", [tree], options: CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));

        compilation.EnsureSourceTypeDeclarationsDeclared();

        Assert.NotNull(compilation.SourceGlobalNamespace.LookupNamespace(name));
        Assert.Null(compilation.SourceGlobalNamespace.LookupNamespace(spelling));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("@match", "match")]
    [InlineData("`Price models`", "Price models")]
    public void ColdDeclarationUsesNestedNamespace(string spelling, string name)
    {
        var tree = SyntaxTree.ParseText($"namespace Outer {{ namespace {spelling} {{ class Item {{}} }} }}");
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var node = Assert.Single(tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>());

        Assert.True(model.TryDeclareAvailableSourceTypeSymbol(node, out var type));
        Assert.Equal(name, type.ContainingNamespace!.Name);
        Assert.Equal("Outer", type.ContainingNamespace.ContainingNamespace!.Name);
        Assert.Same(type, model.GetDeclaredSymbol(node));
        model.GetDiagnostics();
        Assert.Same(type, model.GetDeclaredSymbol(node));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void TypeParametersFollowTheirDeclaration(bool diagnosticsFirst)
    {
        var tree = SyntaxTree.ParseText("class Pair<A, B> { func Map<X, Y>() {} }");
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var parameters = tree.GetRoot().DescendantNodes().OfType<TypeParameterSyntax>().ToArray();
        Assert.Equal(4, parameters.Length);
        if (diagnosticsFirst)
            model.GetDiagnostics();

        foreach (var syntax in parameters.Reverse())
        {
            var symbol = Assert.IsAssignableFrom<TypeParameterSymbol>(model.GetDeclaredSymbol(syntax));
            Assert.Equal(syntax.Identifier.ValueText, symbol.Name);
            var owner = model.GetDeclaredSymbol(syntax.Parent!.Parent!);
            var declared = owner is NamedTypeSymbol type
                ? type.TypeParameters
                : Assert.IsAssignableFrom<MethodSymbol>(owner).TypeParameters;
            Assert.Same(declared[symbol.Ordinal], symbol);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void InitializerBodyRetainsItsConstructor(bool recoverFromType)
    {
        var tree = SyntaxTree.ParseText("class Box { init {}\n static init {} }");
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var type = Assert.Single(tree.GetRoot().Members.OfType<ClassDeclarationSyntax>());
        var initializers = type.Members.OfType<ParameterlessConstructorDeclarationSyntax>().ToArray();
        Assert.Equal(2, initializers.Length);
        var parent = recoverFromType ? model.GetBinder(type) : null;

        foreach (var initializer in initializers.Reverse())
        {
            var binder = model.GetBinder(initializer.Body!, parent);
            var expected = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(initializer));
            Assert.Equal(initializer == initializers[1] ? MethodKind.StaticConstructor : MethodKind.Constructor, expected.MethodKind);
            Assert.Same(expected, binder.ContainingSymbol);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("static func +(left: Box<T>, right: T) -> Box<T> => left", false)]
    [InlineData("static func +(left: Box<T>, right: T) -> Box<T> => left", true)]
    [InlineData("static func implicit(value: Box<T>) -> T => value.Value", false)]
    [InlineData("static func implicit(value: Box<T>) -> T => value.Value", true)]
    public void GenericExtensionParametersBelongToDeclaredMethod(string member, bool declarationFirst)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Box<T>(val Value: T) {}
            extension BoxOps<T> for Box<T> {
                {{member}}
            }
            """);
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var declaration = Assert.Single(tree.GetRoot().DescendantNodes().OfType<BaseMethodDeclarationSyntax>());
        var method = declarationFirst ? Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration)) : null;
        var syntax = declaration.ParameterList.Parameters.Last();
        var parameter = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(syntax));
        method ??= Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));

        Assert.Single(method.TypeParameters);
        Assert.Same(method, parameter.ContainingSymbol);
        Assert.Same(method.Parameters[^1], parameter);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("")]
    [InlineData("static ")]
    public void OrdinaryExtensionMethodRecoveryCountsOnlyInstanceReceivers(string modifier)
    {
        var (model, declaration) = ExtensionMethod(modifier);
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));
        var owner = Assert.IsAssignableFrom<NamedTypeSymbol>(method.ContainingType);

        Assert.Equal(modifier.Length == 0 ? 2 : 1, method.Parameters.Length);
        Assert.Same(method, DeclaredSymbolLookup.LookupMethod(owner, declaration, "Map"));
        Assert.Same(method.Parameters[^1], model.GetDeclaredSymbol(declaration.ParameterList.Parameters.Single()));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("", false)]
    [InlineData("", true)]
    [InlineData("static ", false)]
    [InlineData("static ", true)]
    public void OrdinaryExtensionMethodTypeParameterSkipsReceiverPrefix(string modifier, bool diagnosticsFirst)
    {
        var (model, declaration) = ExtensionMethod(modifier);
        if (diagnosticsFirst)
            model.GetDiagnostics();

        var syntax = Assert.Single(declaration.TypeParameterList!.Parameters);
        var parameter = Assert.IsAssignableFrom<TypeParameterSymbol>(model.GetDeclaredSymbol(syntax));
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(declaration));

        Assert.Equal("U", parameter.Name);
        Assert.Same(method.TypeParameters[1], parameter);
        Assert.Same(method, parameter.ContainingSymbol);
    }

    private static (SemanticModel, MethodDeclarationSyntax) ExtensionMethod(string modifier)
    {
        var tree = SyntaxTree.ParseText($$"""
            class Box<T> {}
            extension BoxOps<T> for Box<T> {
                {{modifier}}func Map<U>(value: U) -> U => value
            }
            """);
        var compilation = Compilation.Create("Test", [tree]);
        var declaration = Assert.Single(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>());
        return (compilation.GetSemanticModel(tree), declaration);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DelegateParameterUsesInvokeSymbol(bool nested, bool diagnosticsFirst)
    {
        const string source = "delegate Transform<T>(ref value: T, other: T) -> T";
        var tree = SyntaxTree.ParseText(nested ? $"class Container {{ {source} }}" : source);
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var syntax = Assert.Single(tree.GetRoot().DescendantNodes().OfType<DelegateDeclarationSyntax>());
        if (diagnosticsFirst)
            model.GetDiagnostics();

        var parameters = syntax.ParameterList.Parameters;
        var second = Assert.IsAssignableFrom<ParameterSymbol>(model.GetDeclaredSymbol(parameters[1]));
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetDeclaredSymbol(syntax));
        var invoke = Assert.Single(type.GetMembers("Invoke").OfType<MethodSymbol>());
        Assert.Same(invoke, second.ContainingSymbol);
        Assert.Same(invoke.Parameters[1], second);
        Assert.Same(invoke.Parameters[0], model.GetDeclaredSymbol(parameters[0]));
        Assert.Equal(RefKind.Ref, invoke.Parameters[0].RefKind);
        Assert.Same(Assert.Single(type.TypeParameters), second.Type);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("fileprivate class Helper {}", "types.rvn", "__fs$368e5dc3_0_27_Helper")]
    [InlineData("fileprivate delegate `Å job`()", "📄/a.rvn", "__fs$b45e184e_0_30_Å_job")]
    [InlineData("fileprivate extension Extras for int {}", "types.rvn", "__fs$528e89d7_0_39_Extras")]
    [InlineData("extension for int {}", "types.rvn", "__ext$438e723a_0_20_extension")]
    [InlineData("extension for int {}", "other.rvn", "__ext$30a7393d_0_20_extension")]
    public void EarlyTypeDeclarationKeepsMetadataIdentity(string source, string path, string expectedName)
    {
        var tree = SyntaxTree.ParseText(source, path: path);
        var compilation = Compilation.Create("Test", [tree]);
        var model = compilation.GetSemanticModel(tree);
        var declaration = Assert.Single(tree.GetRoot().Members);

        Assert.True(model.TryDeclareAvailableSourceTypeSymbol(declaration, out var early));
        Assert.Equal(expectedName, early.MetadataName);
        compilation.EnsureSourceDeclarationsComplete();
        Assert.True(compilation.TryGetDeclaredTypeSymbol(declaration, out var completed));
        Assert.Same(early, completed);
    }

    private const string PathName = "file.rvn";
    private const string Source = "class C { [Obsolete(\"old\")] func F() -> int => 1 }";

    private static SyntaxReference MethodReference(string path = PathName)
        => SyntaxTree.ParseText(Source, path: path).GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single().GetReference();

    private sealed class Lookup(params SyntaxTree[] available) : SourceDeclarationLookup<SyntaxTree>
    {
        public List<SyntaxTree> Requests { get; } = [];

        public SyntaxTree? GetDeclarationModel(SyntaxTree tree)
        {
            Requests.Add(tree);
            return available.Contains(tree) ? tree : null;
        }
    }
}
