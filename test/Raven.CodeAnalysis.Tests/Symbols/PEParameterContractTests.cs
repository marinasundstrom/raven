using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEParameterContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TypeResolutionCachesResolvedOrErrorType(bool missing)
    {
        var provider = new Provider { Missing = missing };
        var symbol = Create(nameof(Fixture.Ordinary), 0, provider);
        Assert.Same(missing ? provider.ErrorTypeSymbol : provider.TypeFor(typeof(int)), symbol.Type);
        Assert.Same(symbol.Type, symbol.Type);
        Assert.Equal(1, provider.TypeReads);
        Assert.Equal(SymbolKind.Parameter, symbol.Kind);
        Assert.Equal("value", symbol.Name);
        Assert.Equal("value", symbol.GetParameterInfo().Name);
    }

    [Theory]
    [InlineData(0, RefKind.None, false, ScopedKind.None)]
    [InlineData(1, RefKind.Ref, true, ScopedKind.None)]
    [InlineData(2, RefKind.In, false, ScopedKind.None)]
    [InlineData(3, RefKind.Out, true, ScopedKind.ScopedRef)]
    public void ReferenceFlagsAndDefaultScopeArePreserved(int ordinal, RefKind kind, bool mutable, ScopedKind scope)
    {
        var symbol = Create(nameof(Fixture.References), ordinal, new Provider());
        Assert.Equal(kind, symbol.RefKind);
        Assert.Equal(ordinal != 0, symbol.IsByRefParameter);
        Assert.Equal(mutable, symbol.IsMutable);
        Assert.Equal(scope, symbol.ScopedKind);
    }

    [Fact]
    public void ParamsAndImplicitNameAttributesRemainIndependent()
    {
        var symbol = Create(nameof(Fixture.Params), 0, new Provider());
        Assert.True(symbol.IsVarParams);
        Assert.True(symbol.HasImplicitName);
        Assert.Null(symbol.BindingPattern);
        Assert.Null(symbol.BindingPattern);
        var ordinary = Create(nameof(Fixture.Ordinary), 0, new Provider());
        Assert.False(ordinary.IsVarParams);
        Assert.False(ordinary.HasImplicitName);
        Assert.False(ordinary.HasExplicitDefaultValue);
    }

    [Theory]
    [InlineData("System.ParamArrayAttribute", true)]
    [InlineData("System.Runtime.CompilerServices.ParamCollectionAttribute", true)]
    [InlineData("Other.ParamArrayAttribute", false)]
    [InlineData(null, false)]
    public void ParamsAttributeIdentityIsExact(string? name, bool expected)
        => Assert.Equal(expected, PEParameterSymbol.IsParamsAttribute(name));

    [Theory]
    [InlineData(0, 42)]
    [InlineData(1, null)]
    [InlineData(2, "value")]
    public void LiteralDefaultsRetainValuesAndAreNotTypeDefaults(int ordinal, object? expected)
    {
        var symbol = Create(nameof(Fixture.Defaults), ordinal, new Provider());
        Assert.True(symbol.HasExplicitDefaultValue);
        Assert.Equal(expected, symbol.ExplicitDefaultValue);
        Assert.Equal(expected, symbol.ExplicitDefaultValue);
        Assert.False(((IParameterDefaultValueInfo)symbol).ExplicitDefaultValueIsTypeDefault);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    [InlineData(5)]
    [InlineData(6)]
    [InlineData(7)]
    [InlineData(8)]
    public void OptionalAttributeSynthesizesTheRuntimeTypeDefault(int ordinal)
    {
        var symbol = Create(nameof(Fixture.Optional), ordinal, new Provider());
        var runtimeType = symbol.GetParameterInfo().ParameterType;
        var expected = runtimeType.IsValueType ? Activator.CreateInstance(runtimeType) : null;
        Assert.True(symbol.HasExplicitDefaultValue);
        Assert.Equal(expected, symbol.ExplicitDefaultValue);
        Assert.Equal(expected, symbol.ExplicitDefaultValue);
        Assert.True(((IParameterDefaultValueInfo)symbol).ExplicitDefaultValueIsTypeDefault);
    }

    [Fact]
    public void GeneratedVisitorsDispatchToParameter()
    {
        var symbol = Create(nameof(Fixture.Ordinary), 0, new Provider());
        var visitor = new Visitor();
        symbol.Accept(visitor);
        Assert.Same(symbol, visitor.Seen);
        Assert.Same(symbol, symbol.Accept(new ReturningVisitor()));
    }

    [Theory]
    [InlineData(RefKind.None, false)]
    [InlineData(RefKind.Ref, true)]
    [InlineData(RefKind.Out, true)]
    [InlineData(RefKind.In, true)]
    [InlineData(RefKind.RefReadOnly, true)]
    [InlineData(RefKind.RefReadOnlyParameter, true)]
    public void ReferenceKindFactsIncludeReadonlyForms(RefKind kind, bool expected)
    {
        Assert.Equal(expected, RefKindFacts.IsByRef(kind));
        Assert.Equal(expected, kind.IsByRef);
    }

    [Fact]
    public void ReferenceTransportUnwrapsTheElementType()
    {
        var provider = new Provider { WrapReferences = true };
        var symbol = Create(nameof(Fixture.References), 1, provider);
        Assert.Same(provider.TypeFor(typeof(int)), symbol.Type);
    }

    [Fact]
    public void ExplicitScopedValueMetadataIsPreserved()
    {
        var symbol = Create(nameof(Fixture.Scoped), 0, new Provider());
        Assert.Equal(ScopedKind.ScopedValue, symbol.ScopedKind);
    }

    [Theory]
    [InlineData(true, true, false)]
    [InlineData(true, true, true)]
    [InlineData(true, false, false)]
    [InlineData(true, false, true)]
    [InlineData(false, true, false)]
    [InlineData(false, true, true)]
    public void ReservedCallbackProjectionRespectsCapabilityAndOwner(bool reserved, bool structural, bool action)
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("ParameterTransport_" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.RunAndCollect);
        var owner = assembly.DefineDynamicModule("Fixture").DefineType(reserved
            ? "System.Runtime.CompilerServices.RuntimeServices" : "Ordinary", TypeAttributes.Public);
        var method = owner.DefineMethod("Call", MethodAttributes.Public | MethodAttributes.Static, typeof(void), [action ? typeof(Action<int>) : typeof(Func<int, int>)]);
        method.DefineParameter(1, ParameterAttributes.None, "callback");
        method.GetILGenerator().Emit(OpCodes.Ret);
        var info = owner.CreateType()!.GetMethod("Call")!.GetParameters()[0];
        var provider = new Provider { UsesStructuralFunctions = structural };
        var module = MetadataSymbolFixture.Make<ModuleSymbol>(SymbolKind.Module, "Module");
        MetadataSymbolFixture.Set(module, "get_ContainingModule", module);
        MetadataSymbolFixture.Set(module, "get_ContainingAssembly", MetadataSymbolFixture.Make<AssemblySymbol>(SymbolKind.Assembly, "Assembly"));
        var global = new SourceNamespaceSymbol("", module, null, [], []);
        var ns = new SourceNamespaceSymbol("System", global, global, [], []);
        var transport = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, action ? "Action" : "Func", TypeKind.Delegate);
        MetadataSymbolFixture.Set(transport, "get_ContainingNamespace", ns);
        var invoke = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "Invoke");
        var parameter = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        MetadataSymbolFixture.Set(parameter, "get_Type", provider.TypeFor(typeof(int)));
        MetadataSymbolFixture.Set(parameter, "get_RefKind", RefKind.In);
        MetadataSymbolFixture.Set(invoke, "get_Parameters", ImmutableArray.Create(parameter));
        MetadataSymbolFixture.Set(invoke, "get_ReturnType", provider.TypeFor(typeof(int)));
        MetadataSymbolFixture.Set(transport, "GetMembers", ImmutableArray.Create<Symbol>(invoke));
        provider.ResolvedOverride = transport;
        var symbol = new PEParameterSymbol(provider, info, invoke, null, null, []);
        Assert.Same(reserved && structural ? provider.StructuralResult : transport, symbol.Type);
        Assert.Equal(reserved && structural ? 1 : 0, provider.Projections);
        if (reserved && structural)
        {
            Assert.Same(provider.TypeFor(typeof(int)), Assert.Single(provider.ProjectedParameters));
            Assert.Equal(RefKind.In, Assert.Single(provider.ProjectedRefKinds));
            Assert.Same(provider.TypeFor(action ? typeof(void) : typeof(int)), provider.ProjectedResult);
        }
    }

    private static PEParameterSymbol Create(string method, int ordinal, Provider provider)
        => new(provider, typeof(Fixture).GetMethod(method)!.GetParameters()[ordinal],
            MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, method), null, null, []);

    private sealed class Provider : ReflectionParameterTypeProvider
    {
        private readonly Dictionary<Type, TypeSymbol> _types = new();
        public bool UsesStructuralFunctions { get; set; }
        public TypeSymbol? ResolvedOverride { get; set; }
        public TypeSymbol StructuralResult => TypeFor(typeof(object));
        public int Projections { get; private set; }
        public ImmutableArray<TypeSymbol> ProjectedParameters { get; private set; }
        public ImmutableArray<RefKind> ProjectedRefKinds { get; private set; }
        public TypeSymbol? ProjectedResult { get; private set; }
        public bool Missing { get; set; }
        public bool WrapReferences { get; set; }
        public int TypeReads { get; private set; }
        public TypeSymbol ErrorTypeSymbol { get; } = MetadataSymbolFixture.Named("Parameters", "Error");
        public NamedTypeSymbol? GetTypeByMetadataName(string name) => null;
        public TypeSymbol? ResolveType(Type type) => null;
        public TypeSymbol GetSpecialType(SpecialType type) => type == SpecialType.System_Void ? TypeFor(typeof(void)) : throw new InvalidOperationException("Unexpected special type");
        public TypeSymbol CreateStructuralFunctionType(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result)
        {
            Projections++;
            ProjectedParameters = parameters;
            ProjectedRefKinds = refKinds;
            ProjectedResult = result;
            return StructuralResult;
        }

        public TypeSymbol? ResolveType(ParameterInfo parameter)
        {
            TypeReads++;
            if (ResolvedOverride is not null) return ResolvedOverride;
            if (Missing) return null;
            var type = TypeFor(parameter.ParameterType.IsByRef ? parameter.ParameterType.GetElementType()! : parameter.ParameterType);
            return WrapReferences && parameter.ParameterType.IsByRef ? new RefTypeSymbol(type) : type;
        }

        internal TypeSymbol TypeFor(Type type)
        {
            if (_types.TryGetValue(type, out var existing)) return existing;
            var symbol = MetadataSymbolFixture.Make<NamedTypeSymbol>(SymbolKind.Type, type.Name,
                type.IsEnum ? TypeKind.Enum : type.IsValueType ? TypeKind.Struct : TypeKind.Class);
            MetadataSymbolFixture.Set(symbol, "get_IsValueType", type.IsValueType);
            MetadataSymbolFixture.Set(symbol, "get_IsRefLikeType", type.IsByRefLike);
            MetadataSymbolFixture.Set(symbol, "get_EnumUnderlyingType", null);
            MetadataSymbolFixture.Set(symbol, "get_BaseType", null);
            if (Enum.TryParse<SpecialType>("System_" + type.Name, out var special))
                MetadataSymbolFixture.Set(symbol, "get_SpecialType", special);
            _types.Add(type, symbol);
            return symbol;
        }
    }

    private sealed class Visitor : SymbolVisitor
    {
        public ParameterSymbol? Seen { get; private set; }
        public override void VisitParameter(ParameterSymbol symbol) => Seen = symbol;
    }

    private sealed class ReturningVisitor : SymbolVisitor<ParameterSymbol>
    {
        public override ParameterSymbol VisitParameter(ParameterSymbol symbol) => symbol;
    }

    public static class Fixture
    {
        public static void Ordinary(int value) { }
        public static void Scoped(scoped Span<int> value) { }
        public static void References(int value, ref int reference, in int input, out int output) => output = 0;
        public static void Params([CompilerGenerated] params int[] values) { }
        public static void Defaults(int number = 42, string? text = null, string label = "value") { }
        public static void Optional([Optional] int number, [Optional] string text, [Optional] Guid id,
            [Optional] DayOfWeek day, [Optional] DateTime date, [Optional] bool flag, [Optional] decimal amount, [Optional] uint unsigned, [Optional] ulong large)
        { }
    }
}
