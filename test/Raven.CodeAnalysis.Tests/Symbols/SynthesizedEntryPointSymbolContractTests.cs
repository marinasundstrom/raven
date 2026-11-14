using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SynthesizedEntryPointSymbolContractTests
{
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
