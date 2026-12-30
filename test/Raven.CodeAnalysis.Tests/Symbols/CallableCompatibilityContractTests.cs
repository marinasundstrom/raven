using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class CallableCompatibilityContractTests
{
    [Fact]
    public void NonDelegateTargetsAndMissingInvokeAreRejected()
    {
        var unit = Type("Unit", SpecialType.System_Unit);
        Assert.False(MethodGroupCompatibility.IsCompatible(Group(Method(unit)), Type("Ordinary"), new GroupServices()));
        var missingInvoke = Delegate(Method(unit));
        Set(missingInvoke, "GetMembers", ImmutableArray<Symbol>.Empty);
        Assert.False(MethodGroupCompatibility.IsCompatible(Group(Method(unit)), missingInvoke, new GroupServices()));
    }

    [Fact]
    public void CandidateConstructionPrecedesSignatureComparison()
    {
        var value = Type("Value");
        var original = Method(Type("Unfixed"));
        var constructed = Method(value);
        var invoke = Method(value);
        var services = new GroupServices();
        services.Constructions[original] = constructed;
        Assert.True(MethodGroupCompatibility.IsCompatible(Group(original), Delegate(invoke), services));
        Assert.Same(invoke, services.LastInvoke);
    }

    [Fact]
    public void RejectedConstructionDoesNotPreventTryingTheNextCandidate()
    {
        var value = Type("Value");
        var rejected = Method(value);
        var accepted = Method(value);
        var services = new GroupServices();
        services.Constructions[rejected] = null;
        Assert.True(MethodGroupCompatibility.IsCompatible(Group(rejected, accepted), Delegate(Method(value)), services));
        Assert.Equal(2, services.ConstructedCount);
    }

    [Fact]
    public void OptionalParametersDoNotCreateDelegateArityBridges()
    {
        var value = Type("Value");
        var optional = P(value);
        Set(optional, "get_HasExplicitDefaultValue", true);
        Assert.False(MethodGroupCompatibility.IsCompatible(Group(Method(value, optional)), Delegate(Method(value)), new GroupServices()));
    }

    [Fact]
    public void OrdinaryInputsAreContravariantAndReturnsCovariant()
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var services = new GroupServices();
        services.Implicit.Add((narrow, wide));
        Assert.True(MethodGroupCompatibility.IsCompatible(Group(Method(narrow, P(wide))), Delegate(Method(wide, P(narrow))), services));
        Assert.False(MethodGroupCompatibility.IsCompatible(Group(Method(wide, P(narrow))), Delegate(Method(narrow, P(wide))), services));
    }

    [Theory]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    [InlineData(RefKind.In)]
    public void ByRefStorageCannotUseValueParameterVariance(RefKind kind)
    {
        var narrow = Type("Narrow");
        var wide = Type("Wide");
        var unit = Type("Unit", SpecialType.System_Unit);
        var services = new GroupServices();
        services.Implicit.Add((narrow, wide));
        Assert.False(MethodGroupCompatibility.IsCompatible(Group(Method(unit, P(wide, kind))), Delegate(Method(unit, P(narrow, kind))), services));
    }

    [Theory]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    [InlineData(RefKind.In)]
    public void MatchingByRefStorageIsAccepted(RefKind kind)
    {
        var value = Type("Value");
        var unit = Type("Unit", SpecialType.System_Unit);
        Assert.True(MethodGroupCompatibility.IsCompatible(Group(Method(unit, P(value, kind))), Delegate(Method(unit, P(value, kind))), new GroupServices()));
        Assert.False(MethodGroupCompatibility.IsCompatible(Group(Method(unit, P(value, kind))), Delegate(Method(unit, P(value))), new GroupServices()));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void ByRefIdentityIgnoresReferenceAnnotationsButPreservesNullableStorage(bool valueType, bool wrapped)
    {
        var type = Type("Storage");
        Set(type, "get_IsValueType", valueType);
        Set(type, "get_IsReferenceType", !valueType);
        Set(type, "get_TypeKind", valueType ? TypeKind.Struct : TypeKind.Class);
        TypeSymbol nullable = new NullableTypeSymbol(type, null, null, null, []);
        TypeSymbol original = type;
        if (wrapped)
        {
            nullable = new RefTypeSymbol(nullable);
            original = new RefTypeSymbol(original);
        }
        var unit = Type("Unit", SpecialType.System_Unit);
        Assert.Equal(!valueType, MethodGroupCompatibility.HasCompatibleSignature(
            Method(unit, P(original, RefKind.Ref)), Method(unit, P(nullable, RefKind.Ref)), new GroupServices()));
    }

    [Theory]
    [InlineData(SpecialType.System_Unit, true)]
    [InlineData(SpecialType.System_Void, true)]
    [InlineData(SpecialType.System_Int32, false)]
    public void VoidDelegateRetainsTheUnitBridge(SpecialType result, bool expected)
    {
        var returns = Type("Result", result);
        Assert.Equal(expected, MethodGroupCompatibility.IsCompatible(Group(Method(returns)), Delegate(Method(Type("Void", SpecialType.System_Void))), new GroupServices()));
    }

    [Fact]
    public void CandidateTraversalHonorsCancellation()
    {
        var value = Type("Value");
        Assert.Throws<OperationCanceledException>(() => MethodGroupCompatibility.IsCompatible(Group(Method(value)), Delegate(Method(value)), new GroupServices { Cancel = true }));
    }

    [Theory]
    [InlineData("void", false, true)]
    [InlineData("void", true, false)]
    [InlineData("Task", false, true)]
    [InlineData("Task", true, false)]
    [InlineData("ValueTask", false, true)]
    [InlineData("ValueTask", true, false)]
    public void NonGenericAsyncTargetsRequireUnitResult(string targetName, bool returnsValue, bool expected)
    {
        var services = new AsyncServices();
        var target = targetName switch
        {
            "void" => Type("Void", SpecialType.System_Void),
            "Task" => services.Task,
            _ => ValueTask(null)
        };
        Assert.Equal(expected, AsyncDelegateCompatibility.IsCompatible(Lambda(returnsValue ? Type("Value") : services.Unit), target, services, out var detail));
        Assert.Equal(!expected, detail is not null);
    }

    [Theory]
    [InlineData(false, true)]
    [InlineData(true, true)]
    [InlineData(false, false)]
    [InlineData(true, false)]
    public void GenericAsyncTargetUsesResultConversion(bool valueTask, bool compatible)
    {
        var services = new AsyncServices();
        var source = Type("Source");
        var destination = Type("Destination");
        if (compatible) services.Implicit.Add((source, destination));
        var target = valueTask ? ValueTask(destination) : services.Wrap(destination);
        Assert.Equal(compatible, AsyncDelegateCompatibility.IsCompatible(Lambda(source), target, services, out var detail));
        if (compatible) Assert.Null(detail);
        else Assert.Contains("does not map", detail);
    }

    [Fact]
    public void OrdinaryReturnTypeIsNotAnAsyncTarget()
    {
        var services = new AsyncServices();
        Assert.False(AsyncDelegateCompatibility.IsCompatible(Lambda(services.Unit), Type("Ordinary"), services, out var detail));
        Assert.Contains("not task-shaped", detail);
    }

    private static NamedTypeSymbol ValueTask(TypeSymbol? result)
    {
        var type = Type("ValueTask");
        Set(type, "get_MetadataName", result is null ? "ValueTask" : "ValueTask`1");
        Set(type, "get_Arity", result is null ? 0 : 1);
        Set(type, "get_TypeArguments", result is null ? ImmutableArray<TypeSymbol>.Empty : ImmutableArray.Create(result));
        var global = Make<NamespaceSymbol>(SymbolKind.Namespace, "");
        Set(global, "get_IsGlobalNamespace", true);
        foreach (var part in new[] { "System", "Threading", "Tasks" })
        {
            var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, part);
            Set(ns, "get_IsGlobalNamespace", false);
            Set(ns, "get_ContainingNamespace", global);
            Set(ns, "get_ContainingSymbol", global);
            global = ns;
        }
        Set(type, "get_ContainingNamespace", global);
        return type;
    }

    private static BoundFunctionExpression Lambda(TypeSymbol result)
        => new([], result, new BoundDefaultValueExpression(result), Method(result), Type("Callback"), [], []);

    private static BoundMethodGroupExpression Group(params MethodSymbol[] methods)
        => new(null, methods.ToImmutableArray(), Type("Group"));

    private static NamedTypeSymbol Delegate(MethodSymbol invoke)
    {
        var type = Type("Callback");
        Set(type, "get_TypeKind", TypeKind.Delegate);
        Set(type, "GetMembers", ImmutableArray.Create<Symbol>(invoke));
        return type;
    }

    private static MethodSymbol Method(TypeSymbol result, params ParameterSymbol[] parameters)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        Set(method, "get_ReturnType", result);
        Set(method, "get_Parameters", parameters.ToImmutableArray());
        return method;
    }

    private static ParameterSymbol P(TypeSymbol type, RefKind kind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_Type", type);
        Set(parameter, "get_RefKind", kind);
        return parameter;
    }

    private static NamedTypeSymbol Type(string name, SpecialType specialType = SpecialType.None)
    {
        var type = Named("Core", name);
        Set(type, "get_SpecialType", specialType);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", 0);
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_IsValueType", false);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_IsNullable", false);
        Set(type, "get_IsUnion", false);
        Set(type, "get_BaseType", null);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        return type;
    }

    private sealed class GroupServices : MethodGroupCompatibilityServices
    {
        internal HashSet<(TypeSymbol, TypeSymbol)> Implicit { get; } = new();
        internal Dictionary<MethodSymbol, MethodSymbol?> Constructions { get; } = new();
        internal bool Cancel { get; init; }
        internal int ConstructedCount { get; private set; }
        internal MethodSymbol? LastInvoke { get; private set; }
        public void ThrowIfCancellationRequested() { if (Cancel) throw new OperationCanceledException(); }
        public MethodSymbol? ConstructCandidate(MethodSymbol candidate, MethodSymbol invoke)
        {
            ConstructedCount++;
            LastInvoke = invoke;
            return Constructions.TryGetValue(candidate, out var value) ? value : candidate;
        }
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) || Implicit.Contains((source, destination)) ? new Conversion(isImplicit: true, isReference: !ReferenceEquals(source, destination), isIdentity: ReferenceEquals(source, destination)) : Conversion.None;
    }

    private sealed class AsyncServices : CallbackInferenceServices
    {
        public RuntimeIterationContract? RuntimeIterationContract => null;
        public TypeSymbol ErrorTypeSymbol { get; } = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        internal NamedTypeSymbol Unit { get; } = Type("Unit", SpecialType.System_Unit);
        internal NamedTypeSymbol Task { get; } = Type("Task", SpecialType.System_Threading_Tasks_Task);
        private NamedTypeSymbol TaskGeneric { get; } = Type("Task", SpecialType.System_Threading_Tasks_Task_T);
        internal HashSet<(TypeSymbol, TypeSymbol)> Implicit { get; } = new();
        internal AsyncServices() => Set(TaskGeneric, "Construct", new Func<object?[]?, object?>(args => Wrap(Assert.Single((TypeSymbol[])args![0]!))));
        internal NamedTypeSymbol Wrap(TypeSymbol value)
        {
            var task = Type("Task");
            Set(task, "get_OriginalDefinition", TaskGeneric);
            Set(task, "get_ConstructedFrom", TaskGeneric);
            Set(task, "get_TypeArguments", ImmutableArray.Create(value));
            return task;
        }
        public NamedTypeSymbol GetSpecialType(SpecialType type) => type switch
        {
            SpecialType.System_Unit => Unit,
            SpecialType.System_Threading_Tasks_Task => Task,
            SpecialType.System_Threading_Tasks_Task_T => TaskGeneric,
            _ => throw new InvalidOperationException(type.ToString())
        };
        public NamedTypeSymbol? GetTypeByMetadataName(string name) => null;
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) || Implicit.Contains((source, destination)) ? new Conversion(isImplicit: true, isIdentity: ReferenceEquals(source, destination)) : Conversion.None;
    }
}
