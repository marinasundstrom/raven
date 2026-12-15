using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using GlobalScope = Raven.CodeAnalysis.GlobalBinder;
using ImportScope = Raven.CodeAnalysis.ImportBinder;
using LocalScope = Raven.CodeAnalysis.LocalScopeBinder;
using Model = Raven.CodeAnalysis.SemanticModel;
using ScopeRuntime = Raven.CodeAnalysis.BinderRuntime;
using UnitScope = Raven.CodeAnalysis.CompilationUnitBinder;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class CompilationUnitBinderTests
{
    [Fact]
    public void LocalScopesInheritTheModelOfTheirOwnCompilationUnit()
    {
        var first = SyntaxTree.ParseText("let x = 1");
        var second = SyntaxTree.ParseText("let y = 2");
        var compilation = Compilation.Create("Files", [first, second]);
        var root = new GlobalScope(compilation, GlobalBinderTests.CreateRuntime(false));
        foreach (var tree in new[] { first, second })
        {
            var model = new Model(compilation, tree);
            var local = new LocalScope(new UnitScope(root, model));
            Assert.Same(model, local.SemanticModel);
            Assert.Same(tree, local.SemanticModel.SyntaxTree);
            Assert.Same(compilation, local.Compilation);
        }
    }

    [Fact]
    public void AliasWinsBeforeOpeningReferencesAndFullLookupAppendsGlobalMatches()
    {
        var runtime = GlobalBinderTests.CreateRuntime(false);
        var reference = Make<AssemblySymbol>(SymbolKind.Assembly, "Reference");
        Set(runtime, "get_ReferencedAssemblySymbols", ImmutableArray.Create(reference));
        var alias = AliasSymbolFactory.Create("Item", Named("Lib", "Other"));
        var model = CreateModel();
        var root = new GlobalScope(model.Compilation, runtime);
        var imports = new ImportScope(root, [], [], new Dictionary<string, IReadOnlyList<AliasSymbol>> { ["Item"] = [alias] });
        var binder = new UnitScope(imports, model);

        Assert.Same(alias, binder.LookupSymbol("Item"));
        var source = Named("Source", "Item");
        Assert.IsType<SourceNamespaceSymbol>(root.DeclaredNamespace).AddMember(source);
        Assert.Collection(binder.LookupSymbols("Item"),
            symbol => Assert.Same(alias, symbol),
            symbol => Assert.Same(source, symbol));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void GlobalFallbackFiltersNonTypesOnlyForTypeQueries(bool includeType)
    {
        var runtime = GlobalBinderTests.CreateRuntime(false);
        var field = Make<Symbol>(SymbolKind.Field, "Item");
        Set(field, "get_UnderlyingSymbol", field);
        var type = Named("Reference", "Item");
        Set(type, "get_UnderlyingSymbol", type);
        ImmutableArray<Symbol> members = includeType ? [field, type] : [field];
        var binder = WithReference(runtime, members);

        Assert.Same(includeType ? type : null, binder.LookupType("Item"));
        Assert.Same(field, binder.LookupSymbol("Item"));
        Assert.Equal(members.Length, binder.LookupSymbols("Item").Count());
    }

    private static UnitScope WithReference(ScopeRuntime runtime, ImmutableArray<Symbol> members)
    {
        var reference = Make<AssemblySymbol>(SymbolKind.Assembly, "Reference");
        var metadata = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(metadata, "LookupType", null);
        Set(metadata, "GetMembers", members);
        Set(reference, "get_GlobalNamespace", metadata);
        Set(runtime, "get_ReferencedAssemblySymbols", ImmutableArray.Create(reference));
        Set(runtime, "GetTypeByMetadataName", null);
        var model = CreateModel();
        return new UnitScope(new GlobalScope(model.Compilation, runtime), model);
    }

    private static Model CreateModel()
    {
        var tree = SyntaxTree.ParseText("");
        return new Model(Compilation.Create("File", [tree]), tree);
    }
}
