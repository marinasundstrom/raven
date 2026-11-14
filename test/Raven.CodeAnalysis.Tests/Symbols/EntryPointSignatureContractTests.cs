using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class EntryPointSignatureContractTests
{
    [Theory]
    [InlineData(1, RefKind.None, true)]
    [InlineData(2, RefKind.None, false)]
    [InlineData(3, RefKind.None, false)]
    [InlineData(1, RefKind.Ref, false)]
    public void CommandLineParameterRequiresAnUnmodifiedOneDimensionalStringArray(int rank, RefKind refKind, bool expected)
    {
        var services = new Services();
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "args");
        Set(parameter, "get_Type", services.CreateArrayTypeSymbol(services.String, rank));
        Set(parameter, "get_RefKind", refKind);
        Assert.Equal(expected, EntryPointSignature.HasValidParameters([parameter], services));
        Assert.True(EntryPointSignature.HasValidParameters([], services));
        Assert.False(EntryPointSignature.HasValidParameters([parameter, parameter], services));
    }

    [Fact]
    public void DefaultHostRecognizesSupportedTaskAndResultShapes()
    {
        var services = new Services();
        var result = Type("Result", SpecialType.None, services.Int, services.String);
        var taskInt = services.TaskOf(services.Int);
        var taskResult = services.TaskOf(result);
        foreach (var type in new[] { services.Int, services.Unit, services.Void, services.Task, taskInt, result, taskResult })
            Assert.True(EntryPointSignature.HasValidReturnType(type, services));
        Assert.False(EntryPointSignature.HasValidReturnType(services.String, services));
        Assert.True(EntryPointSignature.IsAsyncReturnType(taskInt, services, out var returnsInt));
        Assert.True(returnsInt);
        Assert.True(EntryPointSignature.IsAsyncReturnType(taskResult, services, out returnsInt));
        Assert.True(returnsInt);
        Assert.False(EntryPointSignature.IsRuntimeAsyncEntryPointReturnType(taskResult, services, out _));
        Assert.True(EntryPointSignature.IsRuntimeAsyncEntryPointReturnType(taskInt, services, out returnsInt));
        Assert.True(returnsInt);
        Assert.True(EntryPointSignature.RequiresEntryPointBridge(taskResult, services));
        Assert.Same(services.Int, EntryPointSignature.ResolveBridgeReturnType(services, taskResult));
        Assert.Same(services.Unit, EntryPointSignature.ResolveBridgeReturnType(services, services.Task));
    }

    [Fact]
    public void TargetStartupOwnsTaskUnitAndDisablesHostBridge()
    {
        var services = new Services { UsesTargetEntryPoint = true };
        var taskUnit = services.TaskOf(services.Unit);
        Assert.True(EntryPointSignature.HasValidReturnType(taskUnit, services));
        Assert.False(EntryPointSignature.RequiresEntryPointBridge(taskUnit, services));
        Assert.False(EntryPointSignature.HasValidReturnType(services.TaskOf(services.String), services));
        services.UsesTargetEntryPoint = false;
        Assert.False(EntryPointSignature.HasValidReturnType(taskUnit, services));
    }

    [Fact]
    public void PayloadLookupPreservesIdentityAndAnnotatesFailure()
    {
        var services = new Services();
        var result = Type("Result", SpecialType.None, services.Unit, services.String);
        Assert.True(EntryPointSignature.TryGetResultPayloadTypes(result, out var ok, out var error, out var asyncWrapped));
        Assert.Same(services.Unit, ok);
        Assert.Same(services.String, error);
        Assert.False(asyncWrapped);
        Assert.True(EntryPointSignature.TryGetResultPayloadTypes(services.TaskOf(result), out ok, out error, out asyncWrapped));
        Assert.Same(services.Unit, ok);
        Assert.True(asyncWrapped);
        Assert.False(EntryPointSignature.TryGetResultPayloadTypes(services.Int, out ok, out error, out asyncWrapped));
        Assert.Null(ok);
        Assert.Null(error);
        Assert.False(asyncWrapped);
    }

    [Fact]
    public void ResolutionUsesServicesAndFallsBackWhenTaskMetadataIsAbsent()
    {
        var services = new Services();
        Assert.Same(services.Int, EntryPointSignature.ResolveReturnType(services, true));
        Assert.Same(services.Unit, EntryPointSignature.ResolveReturnType(services, false));
        var resolved = Assert.IsAssignableFrom<NamedTypeSymbol>(EntryPointSignature.ResolveAsyncReturnType(services, true));
        Assert.Same(services.Int, Assert.Single(resolved.TypeArguments));
        Assert.Same(services.Task, EntryPointSignature.ResolveAsyncReturnType(services, false));
        Assert.Same(services.String, Assert.IsAssignableFrom<ArrayTypeSymbol>(EntryPointSignature.CreateStringArrayType(services)).ElementType);
        services.HasTaskMetadata = false;
        Assert.Same(services.Unit, EntryPointSignature.ResolveAsyncReturnType(services, true));
        Assert.True(EntryPointSignature.HasValidReturnType(services.TaskOf(services.Int), services));
    }

    [Fact]
    public void MatchesRequiresStaticNongenericMain()
    {
        var services = new Services();
        var method = Make<MethodSymbol>(SymbolKind.Method, "Main");
        Set(method, "get_IsStatic", true);
        Set(method, "get_IsGenericMethod", false);
        Set(method, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(method, "get_ReturnType", services.Unit);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Assert.True(EntryPointSignature.Matches(method, services));
        Set(method, "get_IsStatic", false);
        Assert.False(EntryPointSignature.Matches(method, services));
        Set(method, "get_IsStatic", true);
        Set(method, "get_IsGenericMethod", true);
        Assert.False(EntryPointSignature.Matches(method, services));
    }

    private static NamedTypeSymbol Type(string name, SpecialType special, params TypeSymbol[] arguments)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name);
        Set(type, "get_MetadataName", arguments.Length == 0 ? name : name + "`" + arguments.Length);
        Set(type, "get_SpecialType", special);
        Set(type, "get_Arity", arguments.Length);
        Set(type, "get_IsUnboundGenericType", false);
        Set(type, "get_TypeArguments", arguments.ToImmutableArray());
        Set(type, "get_IsNullable", false);
        return type;
    }

    private sealed class Services : EntryPointServices
    {
        public bool UsesTargetEntryPoint { get; set; }
        public bool HasTaskMetadata { get; set; } = true;
        internal NamedTypeSymbol Int { get; } = Type("Int32", SpecialType.System_Int32);
        internal NamedTypeSymbol Unit { get; } = Type("Unit", SpecialType.System_Unit);
        internal NamedTypeSymbol Void { get; } = Type("Void", SpecialType.System_Void);
        internal NamedTypeSymbol String { get; } = Type("String", SpecialType.System_String);
        internal NamedTypeSymbol Task { get; } = Type("Task", SpecialType.System_Threading_Tasks_Task);
        private readonly NamedTypeSymbol _taskDefinition = Type("Task", SpecialType.System_Threading_Tasks_Task_T);
        private readonly NamespaceSymbol _taskNamespace;

        public Services()
        {
            var global = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
            Set(global, "get_IsGlobalNamespace", true);
            var current = global;
            foreach (var segment in new[] { "System", "Threading", "Tasks" })
            {
                var next = Make<NamespaceSymbol>(SymbolKind.Namespace, segment);
                Set(next, "get_IsGlobalNamespace", false);
                Set(next, "get_ContainingNamespace", current);
                current = next;
            }
            _taskNamespace = current;
            Set(Task, "get_ContainingNamespace", current);
            Set(_taskDefinition, "get_MetadataName", "Task`1");
            Set(_taskDefinition, "get_ContainingNamespace", current);
            Set(_taskDefinition, "Construct", new Func<object?[]?, object?>(args => TaskOf(((TypeSymbol[])args![0]!)[0])));
        }

        internal NamedTypeSymbol TaskOf(TypeSymbol argument)
        {
            var task = Type("Task", SpecialType.None, argument);
            Set(task, "get_OriginalDefinition", _taskDefinition);
            Set(task, "get_ContainingNamespace", _taskNamespace);
            return task;
        }

        public NamedTypeSymbol GetSpecialType(SpecialType special) => special switch
        {
            SpecialType.System_Int32 => Int,
            SpecialType.System_Unit => Unit,
            SpecialType.System_String => String,
            SpecialType.System_Threading_Tasks_Task_T => _taskDefinition,
            _ => throw new InvalidOperationException(special.ToString())
        };
        public NamedTypeSymbol? GetTypeByMetadataName(string name) => !HasTaskMetadata ? null : name switch
        {
            "System.Threading.Tasks.Task" => Task,
            "System.Threading.Tasks.Task`1" => _taskDefinition,
            _ => null
        };
        public TypeSymbol CreateArrayTypeSymbol(TypeSymbol type, int rank = 1, int? fixedLength = null)
            => new ArrayTypeSymbolImplementation(null, type, null, null, null, [], rank, fixedLength);
    }
}
