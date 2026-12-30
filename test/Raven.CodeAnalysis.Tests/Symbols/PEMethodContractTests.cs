using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEMethodContractTests
{
    [Fact]
    public void ConstructionRegistersBeforeReadingSignature()
    {
        var provider = new Provider();
        var method = Create(nameof(Fixture.Map), provider);
        Assert.Same(method, provider.Registered);
        Assert.Same(method.ReflectionMethodBase, provider.RegisteredInfo);
        Assert.Equal(0, provider.TypeReads);
        Assert.Equal("Map", method.Name);
        Assert.Equal(MethodKind.Ordinary, method.MethodKind);
        Assert.True(method.IsStatic);
        Assert.Equal(Accessibility.Public, method.DeclaredAccessibility);
    }

    [Fact]
    public void MetadataIdentityAndCountDoNotResolveTypes()
    {
        var provider = new Provider();
        var method = Create(nameof(Fixture.Map), provider);
        Assert.Equal(2, method.ParameterCount);
        Assert.True(method.TryGetMetadataIdentity(out var module, out var token));
        Assert.Equal(method.ReflectionMethodBase.Module.ModuleVersionId, module);
        Assert.Equal(method.ReflectionMethodBase.MetadataToken, token);
        Assert.Equal($"PE:{module:N}:{token}", ((IMethodLookupIdentity)method).ShallowDeclarationLookupKey);
        Assert.Equal(0, provider.TypeReads);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ReturnTypeIsResolvedOnceWithErrorFallback(bool missing)
    {
        var provider = new Provider { Missing = missing };
        var method = Create(nameof(Fixture.Map), provider);
        Assert.Same(missing ? provider.ErrorTypeSymbol : provider.TypeFor(typeof(int)), method.ReturnType);
        Assert.Same(method.ReturnType, method.ReturnType);
        Assert.Equal(1, provider.TypeReads);
    }

    [Fact]
    public void VoidMethodReturnMapsToUnit()
    {
        var provider = new Provider();
        Assert.Same(provider.Unit, Create(nameof(Fixture.Empty), provider).ReturnType);
    }

    [Theory]
    [InlineData(-1)]
    [InlineData(2)]
    public void InvalidParameterIndexDoesNotResolveTypes(int index)
    {
        var provider = new Provider();
        var method = Create(nameof(Fixture.Map), provider);
        Assert.False(method.TryGetParameterType(index, out var type));
        Assert.Null(type);
        Assert.False(method.TryGetParameterUsage(index, out _, out _));
        Assert.Equal(0, provider.TypeReads);
    }

    [Fact]
    public void ParameterUsageAndNamesAvoidTypeResolution()
    {
        var provider = new Provider();
        var method = Create(nameof(Fixture.Map), provider);
        Assert.True(method.TryGetParameterUsage(0, out var optional, out var variadic));
        Assert.True(optional);
        Assert.False(variadic);
        Assert.True(method.TryGetParameterUsage(1, out optional, out variadic));
        Assert.False(optional);
        Assert.True(variadic);
        Assert.True(method.TryGetParameterRuntimeTypeMetadataName(0, out var name));
        Assert.Equal("System.Int32", name);
        Assert.Equal(0, provider.TypeReads);
    }

    [Fact]
    public void GenericParametersUseRegisteredOwnerAndCacheResults()
    {
        var provider = new Provider();
        var method = Create(nameof(Fixture.Generic), provider);
        Assert.Single(method.TypeParameters);
        Assert.Same(provider.GenericParameter, method.TypeParameters[0]);
        Assert.Same(method.TypeParameters[0], method.TypeArguments[0]);
        Assert.Equal(1, provider.GenericReads);
        Assert.Same(method, provider.GenericOwner);
    }

    [Fact]
    public void VisitorsDispatchToMethod()
    {
        var method = Create(nameof(Fixture.Map), new Provider());
        Assert.Same(method, method.Accept(new Visitor()));
    }

    [Fact]
    public void ParameterSymbolsAndTypesAreCachedIndependently()
    {
        var provider = new Provider();
        var method = Create(nameof(Fixture.Map), provider);
        var parameters = method.Parameters;
        Assert.Equal(2, parameters.Length);
        Assert.Equal(0, provider.TypeReads);
        Assert.Same(parameters[0], method.Parameters[0]);
        Assert.True(method.TryGetParameterType(0, out var type));
        Assert.Same(provider.TypeFor(typeof(int)), type);
        Assert.True(method.TryGetParameterType(0, out var cached));
        Assert.Same(type, cached);
        Assert.Equal(1, provider.TypeReads);
        Assert.Equal(42, parameters[0].ExplicitDefaultValue);
        Assert.True(parameters[1].IsVarParams);
    }

    [Fact]
    public void FailedParameterResolutionReportsErrorWithoutThrowing()
    {
        var provider = new Provider { ThrowOnType = true };
        var method = Create(nameof(Fixture.Map), provider);
        Assert.False(method.TryGetParameterType(0, out var type));
        Assert.Same(provider.ErrorTypeSymbol, type);
        Assert.False(method.IsExtensionMethod);
    }

    [Fact]
    public void ConversionClassificationUsesMetadataWithoutResolvingTypes()
    {
        var provider = new Provider();
        var method = Create(nameof(Fixture.Map), provider);
        Assert.True(((IParameterConversionClassifier)method).TryClassifyParameterConversion(provider.TypeFor(typeof(int)), 0, out var conversion));
        Assert.Equal(ParameterConversionKind.Identity, conversion);
        Assert.Equal(0, provider.TypeReads);
    }

    [Fact]
    public void EmptyAttributesAndInterfaceResultsRemainCached()
    {
        var method = Create(nameof(Fixture.Map), new Provider());
        Assert.Empty(method.GetAttributes());
        Assert.Empty(method.GetAttributes());
        Assert.Empty(method.GetReturnTypeAttributes());
        Assert.Empty(method.GetReturnTypeAttributes());
        Assert.Empty(method.ExplicitInterfaceImplementations);
        Assert.Empty(method.ExplicitInterfaceImplementations);
        Assert.False(method.IsOverride);
        Assert.False(method.IsAsync);
        Assert.False(method.SetsRequiredMembers);
        Assert.False(method.IsExtensionMethod);
        Assert.False(method.TryGetExtensionMarkerName(out var marker));
        Assert.Equal(string.Empty, marker);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ConstructorPathsPreserveIdentityAndVoidReturn(bool explicitOwner)
    {
        var provider = new Provider();
        var owner = MetadataSymbolFixture.Named("Methods", "Constructible");
        var info = typeof(Constructible).GetConstructor(Type.EmptyTypes)!;
        var method = explicitOwner
            ? new PEMethodSymbol(provider, info, owner, owner, [], addAsMember: false)
            : new PEMethodSymbol(provider, info, owner, [], addAsMember: false);
        Assert.Equal(MethodKind.Constructor, method.MethodKind);
        Assert.True(method.IsConstructor);
        Assert.Same(info, method.GetMethodBase());
        Assert.Same(provider.TypeFor(typeof(void)), method.ReturnType);
    }

    [Fact]
    public void ExplicitInterfaceMatchingPreservesConstructedInterface()
    {
        var provider = new Provider();
        var info = typeof(Explicit).GetMethods(BindingFlags.NonPublic | BindingFlags.Instance)
            .Single(method => method.Name.EndsWith(".Map", StringComparison.Ordinal));
        var owner = MetadataSymbolFixture.Named("Methods", "Explicit");
        var method = new PEMethodSymbol(provider, info, owner, [], addAsMember: false);
        Assert.Single(method.ExplicitInterfaceImplementations);
        Assert.Same(provider.ResolvedMethod, method.ExplicitInterfaceImplementations[0]);
        Assert.Equal(typeof(IMap<int>), provider.ResolvedInfo!.DeclaringType);
        Assert.Equal(1, provider.MethodReads);
        Assert.Equal("Map", method.Name);
        Assert.Equal(MethodKind.ExplicitInterfaceImplementation, method.MethodKind);
    }

    [Theory]
    [InlineData(nameof(Fixture.Empty), false)]
    [InlineData(nameof(Fixture.Map), false)]
    [InlineData(nameof(Fixture.TaskResult), true)]
    [InlineData(nameof(Fixture.GenericTaskResult), true)]
    [InlineData(nameof(Fixture.ValueTaskResult), false)]
    public void AsyncClassificationUsesTaskReturnShape(string name, bool expected)
    {
        var provider = new Provider();
        Assert.Equal(expected, Create(name, provider).IsAsync);
        Assert.Equal(0, provider.TypeReads);
    }

    private static PEMethodSymbol Create(string name, Provider provider)
    {
        var owner = MetadataSymbolFixture.Named("Methods", "Fixture");
        MetadataSymbolFixture.Set(owner.ContainingNamespace!, "get_ContainingModule", MetadataSymbolFixture.Make<ModuleSymbol>(SymbolKind.Module, "Fixture"));
        return new(provider, typeof(Fixture).GetMethod(name)!, owner, [], addAsMember: false);
    }

    private sealed class Provider : ReflectionMethodTypeProvider
    {
        private readonly Dictionary<Type, TypeSymbol> _types = new();
        public MethodSymbol? Registered { get; private set; }
        public MethodBase? RegisteredInfo { get; private set; }
        public MethodSymbol? GenericOwner { get; private set; }
        public MethodInfo? ResolvedInfo { get; private set; }
        public int MethodReads { get; private set; }
        public MethodSymbol ResolvedMethod { get; } = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Map");
        public int TypeReads { get; private set; }
        public int GenericReads { get; private set; }
        public bool Missing { get; init; }
        public bool ThrowOnType { get; init; }
        public bool UsesStructuralFunctions => false;
        public TypeSymbol ErrorTypeSymbol { get; } = MetadataSymbolFixture.Named("Methods", "Error");
        public TypeSymbol Unit { get; } = MetadataSymbolFixture.Named("Methods", "Unit");
        public TypeParameterSymbol GenericParameter { get; } = MetadataSymbolFixture.Parameter("T", 0);
        public void RegisterMethodSymbol(MethodBase info, MethodSymbol symbol) { RegisteredInfo = info; Registered = symbol; }
        public TypeParameterSymbol ResolveMethodTypeParameter(Type type, MethodSymbol owner) { GenericReads++; GenericOwner = owner; return GenericParameter; }
        public MethodSymbol? ResolveMethodSymbol(MethodInfo info) { MethodReads++; ResolvedInfo = info; return ResolvedMethod; }
        public NamedTypeSymbol? GetTypeByMetadataName(string name) => null;
        public TypeSymbol? ResolveType(Type type) => TypeFor(type);
        public TypeSymbol? ResolveType(ParameterInfo parameter) { TypeReads++; if (ThrowOnType) throw new InvalidOperationException("Unavailable dependency"); return Missing ? null : TypeFor(parameter.ParameterType); }
        public TypeSymbol GetSpecialType(SpecialType type) => type == SpecialType.System_Unit ? Unit : TypeFor(typeof(void));
        public TypeSymbol CreateStructuralFunctionType(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result) => throw new InvalidOperationException();
        public TypeSymbol TypeFor(Type type)
        {
            if (_types.TryGetValue(type, out var existing)) return existing;
            var symbol = MetadataSymbolFixture.Named("Methods", type.Name);
            MetadataSymbolFixture.Set(symbol, "get_IsNullable", false);
            if (Enum.TryParse<SpecialType>("System_" + type.Name, out var special)) MetadataSymbolFixture.Set(symbol, "get_SpecialType", special);
            _types.Add(type, symbol);
            return symbol;
        }
    }

    private sealed class Visitor : SymbolVisitor<MethodSymbol>
    {
        public override MethodSymbol VisitMethod(MethodSymbol symbol) => symbol;
    }

    public sealed class Constructible { }

    public interface IMap<T> { T Map(T value); }

    public sealed class Explicit : IMap<int>
    {
        int IMap<int>.Map(int value) => value;
    }

    public static class Fixture
    {
        public static int Map(int value = 42, params string[] rest) => value;
        public static void Empty() { }
        public static Task TaskResult() => Task.CompletedTask;
        public static Task<int> GenericTaskResult() => Task.FromResult(1);
        public static ValueTask ValueTaskResult() => ValueTask.CompletedTask;
        public static T Generic<T>(T value) => value;
    }
}
