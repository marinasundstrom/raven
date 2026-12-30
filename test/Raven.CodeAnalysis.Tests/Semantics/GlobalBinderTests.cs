using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using GlobalScope = Raven.CodeAnalysis.GlobalBinder;
using NamespaceScope = Raven.CodeAnalysis.NamespaceBinder;
using ScopeRuntime = Raven.CodeAnalysis.BinderRuntime;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class GlobalBinderTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingSimpleNameUsesTheSelectedMetadataFallback(bool suppressed)
    {
        var runtime = CreateRuntime(suppressed);
        var expected = Named("Reference", "Item");
        Set(runtime, "DeclareIndexedSourceType", null);
        Set(runtime, suppressed ? "TryGetMetadataReferenceTypeByMetadataName" : "GetTypeByMetadataName",
            new Func<object?[]?, object?>(args =>
            {
                Assert.Equal("Item", Assert.Single(args!));
                return expected;
            }));
        var compilation = Compilation.Create("Global");
        var root = new GlobalScope(compilation, runtime);

        Assert.Null(root.ParentBinder);
        Assert.Same(compilation, root.Compilation);
        Assert.Same(root.DeclaredNamespace, root.CurrentNamespace);
        Assert.Same(expected, root.LookupType("Item"));
        var child = new NamespaceScope(root, Make<NamespaceSymbol>(SymbolKind.Namespace, "Nested"));
        Assert.Same(compilation, child.Compilation);
    }

    [Fact]
    public void IndexedHitSkipsMetadataFallbackDuringSuppressedQuery()
    {
        var runtime = CreateRuntime(true);
        var expected = Named("Source", "Item");
        Set(runtime, "DeclareIndexedSourceType", expected);
        var root = new GlobalScope(Compilation.Create("Global"), runtime);

        Assert.Same(expected, root.LookupType("Item"));
    }

    [Fact]
    public void DeclaredSourceTypeWinsWithoutMetadataOrIndexQueries()
    {
        var runtime = CreateRuntime(false);
        var root = new GlobalScope(Compilation.Create("Global"), runtime);
        var expected = Named("Source", "Item");
        Assert.IsType<SourceNamespaceSymbol>(root.DeclaredNamespace).AddMember(expected);

        Assert.Same(expected, root.LookupType("Item"));
    }

    [Fact]
    public void RootExtensionLookupRequestsTheSourceGlobalNamespace()
    {
        var runtime = CreateRuntime(false);
        var root = new GlobalScope(Compilation.Create("Global"), runtime);
        var declarations = 0;
        Set(runtime, "EnsureSourceExtensionScopeDeclared", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(root.DeclaredNamespace, Assert.Single(args!));
            declarations++;
            return null;
        }));
        Set(runtime, "get_SourceDeclarationsDeclared", true);

        Assert.Empty(root.LookupExtensionMethodsByName("Missing"));
        Assert.Equal(1, declarations);
    }

    internal static ScopeRuntime CreateRuntime(bool suppressed)
    {
        var runtime = Make<ScopeRuntime>(SymbolKind.Assembly, "Compiler");
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Source");
        var module = Make<ModuleSymbol>(SymbolKind.Module, "Source");
        Set(assembly, "get_ContainingModule", module);
        Set(module, "get_ContainingAssembly", assembly);
        var global = new SourceNamespaceSymbol("", assembly, null, [], []);
        Set(runtime, "EnsureSetup", new Func<object?[]?, object?>(_ =>
        {
            Set(runtime, "get_SourceGlobalNamespace", global);
            return null;
        }));
        Set(runtime, "get_ReferencedAssemblySymbols", ImmutableArray<AssemblySymbol>.Empty);
        Set(runtime, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", suppressed);
        Set(runtime, "get_SourceDeclarationsDeclared", false);
        Set(runtime, "get_SymbolLookup", new CompilationSymbolLookup(runtime));
        return runtime;
    }
}
