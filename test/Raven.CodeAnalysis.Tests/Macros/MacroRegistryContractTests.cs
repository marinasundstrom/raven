using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "Shared")]
public sealed class MacroRegistryContractTests
{
    [Fact]
    public void RegistrationKeepsDefinitionIdentityAndNormalizesMethodExecutor()
    {
        var macro = new Free();
        var registry = Registry(macro);
        var tree = Tree("import Example.*\nclass C {}");
        Assert.Empty(registry.Diagnostics);
        Assert.Same(macro, Assert.Single(registry.GetMacros(MacroKind.Freestanding)));
        Assert.Empty(registry.GetMacros(MacroKind.AttachedDeclaration));
        Assert.Equal(new[] { "Example" }, registry.Namespaces);
        Assert.True(registry.TryResolveFreestandingMacro([tree], Context(tree), "M", out var loaded, out var ambiguous));
        Assert.False(ambiguous);
        Assert.Same(macro, loaded.Macro);
        Assert.Same(macro, loaded.Descriptor.Definition);
        Assert.IsType<MethodMacroExecutorAdapter>(loaded.Executor);
        Assert.Equal("Example.M", loaded.CanonicalName);
    }

    [Theory]
    [InlineData("M", true)]
    [InlineData("short", true)]
    [InlineData("other", true)]
    [InlineData("m", false)]
    [InlineData("MMacro", false)]
    [InlineData("Example.M", true)]
    [InlineData("Example.short", false)]
    public void FreestandingNamesAndAliasesRespectScopeAndCase(string name, bool expected)
    {
        var registry = Registry(new Free(alias: "other"));
        var tree = Tree("import Example.*\nclass C {}");
        Assert.Equal(expected, registry.TryResolveFreestandingMacro([tree], Context(tree), name, out _, out var ambiguous));
        Assert.False(ambiguous);
        var withoutImport = Tree("class C {}");
        Assert.True(registry.TryResolveFreestandingMacro([withoutImport], Context(withoutImport), "Example.M", out _, out _));
        Assert.False(registry.TryResolveFreestandingMacro([withoutImport], Context(withoutImport), "short", out _, out _));
    }

    [Fact]
    public void AttachedSuffixMatchingAndAliasCollisionsRetainAmbiguity()
    {
        var tree = Tree("import Example.*\nclass C {}");
        var context = Context(tree);
        var registry = Registry(new Attached("Mark"));
        Assert.True(registry.TryResolveAttachedMacro([tree], context, "MarkMacro", out var loaded, out _));
        Assert.Equal("Example.Mark", loaded.CanonicalName);
        var collision = Registry(new Attached("Mark"), new Attached("MarkMacro"));
        Assert.False(collision.TryResolveAttachedMacro([tree], context, "MarkMacro", out var missing, out var ambiguous));
        Assert.True(ambiguous);
        Assert.Equal(default, missing);
        var aliases = Registry(new Free("One"), new Free("Two"));
        Assert.False(aliases.TryResolveFreestandingMacro([tree], context, "short", out _, out ambiguous));
        Assert.True(ambiguous);
        Assert.True(aliases.TryResolveFreestandingMacro([tree], context, "Example.One", out _, out ambiguous));
        Assert.False(ambiguous);
    }

    [Fact]
    public void ScopeCombinesCurrentNestedRelativeAndGlobalImports()
    {
        var tree = Tree("namespace Outer { import Parent.*\nnamespace Inner { import Relative.*\nclass C {} } }");
        var globals = Tree("global { import GlobalMacros.* }");
        var context = Context(tree);
        SyntaxTree[] trees = [tree, globals];
        Assert.True(MacroRegistry.IsNamespaceInScope(trees, context, ""));
        Assert.True(MacroRegistry.IsNamespaceInScope(trees, context, "Outer.Inner"));
        Assert.True(MacroRegistry.IsNamespaceInScope(trees, context, "Relative"));
        Assert.True(MacroRegistry.IsNamespaceInScope(trees, context, "Parent"));
        Assert.True(MacroRegistry.IsNamespaceInScope(trees, context, "Outer.Inner.Relative"));
        Assert.True(MacroRegistry.IsNamespaceInScope(trees, context, "GlobalMacros"));
        Assert.False(MacroRegistry.IsNamespaceInScope(trees, context, "globalmacros"));
        Assert.False(MacroRegistry.IsNamespaceInScope(trees, context, "Other"));
    }

    [Fact]
    public void VisibleNamesDeduplicateAliasesAndRetainDescriptorIdentity()
    {
        var macro = new Free(alias: "short");
        var registry = Registry(macro, new Free("Global", ""), new Free("Hidden", "Other"));
        var tree = Tree("import Example.*\nclass C {}");
        var visible = registry.GetVisibleMacros([tree], Context(tree), MacroKind.Freestanding).ToArray();
        Assert.Equal(new[] { "Global", "M", "short", "short" }, visible.Select(x => x.Name).OrderBy(x => x, StringComparer.Ordinal));
        var named = Assert.Single(visible.Where(x => x.Name == "M"));
        var alias = Assert.Single(visible.Where(x => x.Name == "short" && ReferenceEquals(x.Descriptor.Definition, macro)));
        Assert.Same(named.Descriptor, alias.Descriptor);
        Assert.Empty(registry.GetVisibleMacros([tree], Context(tree), (MacroKind)99));
        Assert.Empty(registry.GetMacros((MacroKind)99));
    }

    [Fact]
    public void DuplicateAndInvalidProvidersReportDiagnosticsWithoutDroppingEarlierMacros()
    {
        var first = new Free();
        var registry = MacroRegistry.Create([new MacroReference(first), new MacroReference(new Free()),
            new MacroReference(new Invalid()), new MacroReference(typeof(Throwing)), new MacroReference(new Attached("M"))]);
        Assert.Equal(new[] { "RAVM002", "RAVM004", "RAVM001" }, registry.Diagnostics.Select(d => d.Id));
        Assert.Same(first, Assert.Single(registry.GetMacros(MacroKind.Freestanding)));
        Assert.Single(registry.GetMacros(MacroKind.AttachedDeclaration));
        Assert.Contains("Example.M", registry.Diagnostics[0].GetMessage());
        Assert.Contains("provider failure", registry.Diagnostics[2].GetMessage());
    }

    [Fact]
    public void LoadedSnapshotsHaveRecordValueSemantics()
    {
        var tree = Tree("import Example.*\nclass C {}");
        var registry = Registry(new Attached("Mark"), new Free());
        Assert.True(registry.TryResolveAttachedMacro([tree], Context(tree), "Mark", out var attached, out _));
        var same = new LoadedAttachedMacro(attached.Origin, attached.Descriptor, attached.Executor, attached.CanonicalName, attached.Aliases);
        Assert.True(attached == same);
        Assert.Equal(attached.GetHashCode(), same.GetHashCode());
        Assert.False(attached == new LoadedAttachedMacro("other", attached.Descriptor, attached.Executor, attached.CanonicalName, attached.Aliases));
        Assert.True(registry.TryResolveFreestandingMacro([tree], Context(tree), "M", out var free, out _));
        var freeCopy = new LoadedFreestandingMacro(free.Origin, free.Descriptor, free.Executor, free.CanonicalName, free.Aliases);
        Assert.True(free == freeCopy);
        Assert.Equal(free.GetHashCode(), freeCopy.GetHashCode());
        Assert.Same(free.Descriptor.Definition, free.Macro);
    }

    [Theory]
    [InlineData("M", false, "", "M")]
    [InlineData("Example.M", true, "Example", "M")]
    [InlineData("A.B.M", true, "A.B", "M")]
    [InlineData("A::M", true, "", "A::M")]
    public void NameHelpersRetainExistingSeparatorRules(string name, bool qualified, string ns, string simple)
    {
        Assert.Equal(qualified, MacroRegistry.IsQualifiedName(name));
        Assert.Equal(ns, MacroRegistry.GetNamespace(name));
        Assert.Equal(simple, MacroRegistry.GetSimpleName(name));
    }

    private static MacroRegistry Registry(params IMacroDefinition[] macros)
        => MacroRegistry.Create(macros.Select(m => new MacroReference(m)));

    private static SyntaxTree Tree(string text)
    {
        var tree = SyntaxTree.ParseText(text);
        Assert.Empty(tree.GetDiagnostics());
        return tree;
    }

    private static SyntaxNode Context(SyntaxTree tree)
        => tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();

    [MacroAlias("short")]
    public sealed class Free(string name = "M", string ns = "Example", string? alias = null) : IMacroDefinition
    {
        public string Name => name;
        public string Namespace => ns;
        public string? Alias => alias;
        public FreestandingMacroExpansionResult Expand() => FreestandingMacroExpansionResult.Empty;
    }

    public sealed class Attached(string name) : IMacroDefinition
    {
        public string Name => name;
        public string Namespace => "Example";
        public MacroExpansionResult Expand() => MacroExpansionResult.Empty;
    }

    public sealed class Invalid : IMacroDefinition { }

    public sealed class Throwing : IMacroDefinition
    {
        public Throwing() => throw new InvalidOperationException("provider failure");
        public FreestandingMacroExpansionResult Expand() => FreestandingMacroExpansionResult.Empty;
    }
}
