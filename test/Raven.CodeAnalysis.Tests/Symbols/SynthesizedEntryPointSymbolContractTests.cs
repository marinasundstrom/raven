using System.Collections.Immutable;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SynthesizedEntryPointSymbolContractTests
{
    [Fact]
    public void ExecutableTreesSuppressEmptyFallbackAndRetainSourceOrder()
    {
        var empty = Parse("");
        var first = Parse("namespace One.Two\nreturn 1");
        var second = Parse("let other = 2");
        var compilation = Compilation.Create("Test", [empty, first, second]);
        var global = NewNamespace();
        var named = NewNamespace();
        var resolutions = new List<string>();
        compilation.InitializeTopLevelPrograms(new Services(), MacroRegistry.Create([]), global, name =>
        {
            resolutions.Add(name);
            return named;
        });

        Assert.Same(first, compilation.SyntaxTreeWithFileScopedCode);
        Assert.Equal(new[] { "One.Two" }, resolutions);
        Assert.Same(first, Assert.Single(named.GetMembers()).DeclaringSyntaxReferences.Single().SyntaxTree);
        Assert.Same(second, Assert.Single(global.GetMembers()).DeclaringSyntaxReferences.Single().SyntaxTree);
    }

    [Fact]
    public void FallbackSkipsDeclarationsAndExplicitMainAndUsesGlobalNamespace()
    {
        var empty = Parse("namespace Empty");
        var compilation = Compilation.Create("Test", [Parse("class A {}"), Parse("func Main() {}"), empty, Parse("")]);
        var global = NewNamespace();
        compilation.InitializeTopLevelPrograms(new Services(), MacroRegistry.Create([]), global,
            _ => throw new InvalidOperationException("Fallback must use the global namespace."));

        Assert.Same(empty, compilation.SyntaxTreeWithFileScopedCode);
        var program = Assert.IsType<SynthesizedProgramClassSymbol>(Assert.Single(global.GetMembers()));
        Assert.False(Assert.Single(program.GetMembers().OfType<SynthesizedMainMethodSymbol>()).ContainsExecutableCode);
    }

    [Fact]
    public void DeclarationsAloneDoNotSynthesizeAProgram()
    {
        var compilation = Compilation.Create("Test", [Parse("class C {}"), Parse("func Main() {}")]);
        var global = NewNamespace();
        compilation.InitializeTopLevelPrograms(new Services(), MacroRegistry.Create([]), global, _ => null);
        Assert.Null(compilation.SyntaxTreeWithFileScopedCode);
        Assert.Empty(global.GetMembers());
    }

    [Theory]
    [InlineData(MacroInvocationTargets.NamespaceMember, true)]
    [InlineData(MacroInvocationTargets.NamespaceMember | MacroInvocationTargets.TypeMember, true)]
    [InlineData(MacroInvocationTargets.NamespaceMember | MacroInvocationTargets.Statement, false)]
    [InlineData(MacroInvocationTargets.NamespaceMember | MacroInvocationTargets.Expression, false)]
    [InlineData(MacroInvocationTargets.TypeMember, false)]
    public void DeclarationOnlyNamespaceMacrosAreExcludedFromExecutableStatements(MacroInvocationTargets targets, bool removed)
    {
        var tree = Parse("let before = 1\nGenerate! { source }\nlet after = 2\nGenerate! { other }");
        var compilation = Compilation.Create("Test", [tree]);
        var scope = compilation.GetFileScopeInfo(tree.GetRoot());
        Assert.Equal(4, scope.Globals.Count);
        var registry = MacroRegistry.Create([new MacroReference(new GenerateMacro(targets))]);

        var statements = compilation.GetBindableGlobalStatements(scope, registry);

        if (removed)
            Assert.Equal(new[] { scope.Globals[0], scope.Globals[2] }, statements);
        else
            Assert.Same(scope.Globals, statements);
        Assert.Same(scope.Globals, compilation.GetBindableGlobalStatements(scope, MacroRegistry.Create([])));
    }

    [Fact]
    public void DeclarationMacroDoesNotClaimTheFirstExecutableTree()
    {
        var macro = Parse("Generate! { source }");
        var executable = Parse("namespace Other\nreturn 42");
        var compilation = Compilation.Create("Test", [macro, executable]);
        var registry = MacroRegistry.Create([new MacroReference(new GenerateMacro(MacroInvocationTargets.NamespaceMember))]);
        var global = NewNamespace();
        compilation.InitializeTopLevelPrograms(new Services(), registry, global, _ => null);
        Assert.Same(executable, compilation.SyntaxTreeWithFileScopedCode);
        Assert.Same(executable, Assert.Single(global.GetMembers()).DeclaringSyntaxReferences.Single().SyntaxTree);
    }

    private static SourceNamespaceSymbol NewNamespace()
    {
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Test");
        var module = Make<ModuleSymbol>(SymbolKind.Module, "Test");
        Set(assembly, "get_ContainingModule", module);
        Set(module, "get_ContainingAssembly", assembly);
        return new SourceNamespaceSymbol("", assembly, null, [], []);
    }

    private static SyntaxTree Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree;
    }

    public sealed class GenerateMacro(MacroInvocationTargets targets) : IMacroDefinition
    {
        public string Namespace => "";
        public string Name => "Generate";
        public MacroInvocationTargets InvocationTargets => targets;
        public FreestandingMacroExpansionResult Expand() => throw new InvalidOperationException("Selection must not expand macros.");
    }


    [Theory]
    [InlineData("", false, false, false)]
    [InlineData("let number = 42", true, false, false)]
    [InlineData("return 42", true, true, false)]
    [InlineData("await Read()", true, false, true)]
    [InlineData("return await Read()", true, true, true)]
    [InlineData("let read = func() { return await Read() }", true, false, false)]
    public void TopLevelSynthesisReusesSymbolsPerTree(string source, bool runnable, bool returnsInt, bool requiresAsync)
    {
        var services = new Services();
        var owner = Make<NamespaceSymbol>(SymbolKind.Namespace, "Test");
        Set(owner, "get_ContainingAssembly", null);
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        var compilation = Compilation.Create("Program", [tree]);
        var root = tree.GetRoot();
        var globals = compilation.GetFileScopeInfo(root).Globals;
        var members = compilation.GetOrCreateTopLevelProgram(services, root, owner, globals);
        var repeated = compilation.GetOrCreateTopLevelProgram(services, root, owner, globals);

        Assert.Same(members.Program, repeated.Program);
        Assert.Same(members.Main, repeated.Main);
        Assert.Same(members.Async, repeated.Async);
        Assert.Same(owner, members.Program.ContainingNamespace);
        Assert.Same(members.Program, members.Main.ContainingType);
        Assert.Same(members.Async, members.Main.AsyncImplementation);
        Assert.Equal(runnable, members.Main.ContainsExecutableCode);
        Assert.Same(returnsInt ? services.Int : services.Unit, members.Main.ReturnType);
        Assert.Equal(requiresAsync, members.Async is not null);
        Assert.Same(tree, Assert.Single(members.Main.DeclaringSyntaxReferences).SyntaxTree);
        Assert.Same(tree, Assert.Single(members.Program.Locations).SourceTree);
    }

    [Fact]
    public void ProgramUsesCanonicalObjectAndStaticClassShape()
    {
        var services = new Services();
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Test");
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Test");
        var module = Make<ModuleSymbol>(SymbolKind.Module, "Test");
        Set(ns, "get_ContainingAssembly", assembly);
        Set(ns, "get_ContainingModule", module);
        var program = new SynthesizedProgramClassSymbol(services, ns, [], []);
        Assert.Same(services.Object, program.BaseType);
        Assert.Same(assembly, program.ContainingAssembly);
        Assert.Same(module, program.ContainingModule);
        Assert.True(program.IsStatic);
        Assert.True(program.IsAbstract);
        Assert.True(program.IsClosed);
        Assert.True(program.IsImplicitlyDeclared);
        Assert.Equal(Accessibility.Internal, program.DeclaredAccessibility);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MainPreservesReturnTypeFlagsAndOwnedArguments(bool returnsInt)
    {
        var services = new Services();
        var program = services.Program();
        var implementation = new SynthesizedMainAsyncMethodSymbol(program, [], [], returnsInt);
        var main = new SynthesizedMainMethodSymbol(program, [], [], returnsInt, returnsInt, implementation);
        Assert.Same(returnsInt ? services.Int : services.Unit, main.ReturnType);
        Assert.Equal(returnsInt, main.ContainsExecutableCode);
        Assert.Same(implementation, main.AsyncImplementation);
        Assert.True(main.IsStatic);
        Assert.True(main.IsImplicitlyDeclared);
        Assert.True(implementation.IsAsync);
        Assert.True(implementation.IsStatic);
        Assert.True(implementation.IsImplicitlyDeclared);
        if (returnsInt)
            Assert.Same(services.Int, Assert.Single(((NamedTypeSymbol)implementation.ReturnType).TypeArguments));
        else
            Assert.Same(services.Task, implementation.ReturnType);
        foreach (var method in new MethodSymbol[] { main, implementation })
        {
            var parameter = Assert.Single(method.Parameters);
            Assert.Equal("args", parameter.Name);
            Assert.Same(method, parameter.ContainingSymbol);
            Assert.Same(program, parameter.ContainingType);
            var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(parameter.Type);
            Assert.Equal(1, array.Rank);
            Assert.Same(services.String, array.ElementType);
        }
        Assert.Null(new SynthesizedMainMethodSymbol(services.Program(), [], [], false, false, null).AsyncImplementation);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void BridgeClonesParametersWithItsOwnOwnership(bool hasParameter)
    {
        var services = new Services();
        var program = services.Program();
        var original = Make<MethodSymbol>(SymbolKind.Method, "Main");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "input");
        Set(parameter, "get_Type", services.String);
        Set(parameter, "get_RefKind", RefKind.Ref);
        Set(original, "get_Parameters", hasParameter ? ImmutableArray.Create(parameter) : ImmutableArray<ParameterSymbol>.Empty);
        var bridge = new SynthesizedEntryPointBridgeMethodSymbol(program, [], [], services.Int, original);
        Assert.Same(original, bridge.AsyncImplementation);
        Assert.Same(services.Int, bridge.ReturnType);
        Assert.True(bridge.IsStatic);
        Assert.True(bridge.IsImplicitlyDeclared);
        Assert.Equal("<Main>_EntryPoint", bridge.Name);
        if (hasParameter)
        {
            var copy = Assert.Single(bridge.Parameters);
            Assert.NotSame(parameter, copy);
            Assert.Equal("input", copy.Name);
            Assert.Same(services.String, copy.Type);
            Assert.Equal(RefKind.Ref, copy.RefKind);
            Assert.Same(bridge, copy.ContainingSymbol);
        }
        else
            Assert.Empty(bridge.Parameters);
    }

    private sealed class Services : EntryPointServices
    {
        public bool UsesTargetEntryPoint => false;
        internal NamedTypeSymbol Object { get; } = Type(SpecialType.System_Object);
        internal NamedTypeSymbol Int { get; } = Type(SpecialType.System_Int32);
        internal NamedTypeSymbol Unit { get; } = Type(SpecialType.System_Unit);
        internal NamedTypeSymbol String { get; } = Type(SpecialType.System_String);
        internal NamedTypeSymbol Task { get; } = Type(SpecialType.System_Threading_Tasks_Task);
        private readonly NamedTypeSymbol _taskDefinition = Type(SpecialType.System_Threading_Tasks_Task_T);

        internal Services()
        {
            Set(_taskDefinition, "Construct", new Func<object?[]?, object?>(args =>
            {
                var result = Type(SpecialType.None);
                Set(result, "get_TypeArguments", ((TypeSymbol[])args![0]!).ToImmutableArray());
                return result;
            }));
        }

        internal SynthesizedProgramClassSymbol Program() => new(this, Make<NamespaceSymbol>(SymbolKind.Namespace, "Test"), [], []);

        private static NamedTypeSymbol Type(SpecialType special)
        {
            var type = Make<NamedTypeSymbol>(SymbolKind.Type, special.ToString());
            Set(type, "get_SpecialType", special);
            Set(type, "get_IsRefLikeType", false);
            return type;
        }

        public NamedTypeSymbol GetSpecialType(SpecialType special) => special switch
        {
            SpecialType.System_Object => Object,
            SpecialType.System_Int32 => Int,
            SpecialType.System_Unit => Unit,
            SpecialType.System_String => String,
            SpecialType.System_Threading_Tasks_Task_T => _taskDefinition,
            _ => throw new InvalidOperationException(special.ToString())
        };

        public NamedTypeSymbol? GetTypeByMetadataName(string name) => name switch
        {
            "System.Threading.Tasks.Task" => Task,
            "System.Threading.Tasks.Task`1" => _taskDefinition,
            _ => null
        };

        public TypeSymbol CreateArrayTypeSymbol(TypeSymbol type, int rank = 1, int? fixedLength = null)
            => new ArrayTypeSymbolImplementation(null, type, null, null, null, [], rank, fixedLength);
    }
}
