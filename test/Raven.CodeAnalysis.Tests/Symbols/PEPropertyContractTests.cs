using System.Reflection;
using System.Reflection.Emit;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEPropertyContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TypeResolutionCachesResolvedOrErrorType(bool missing)
    {
        var provider = new Provider();
        provider.ResolvedType = missing ? null : MetadataSymbolFixture.Named("Properties", "Example.Handler");
        var symbol = Create(typeof(Properties).GetProperty(nameof(Properties.Changed))!, provider);
        Assert.Same(provider.ResolvedType ?? provider.ErrorTypeSymbol, symbol.Type);
        Assert.Same(symbol.Type, symbol.Type);
        Assert.Equal(1, provider.TypeReads);
    }

    [Theory]
    [InlineData(nameof(Properties.Changed), false)]
    [InlineData(nameof(Properties.StaticChanged), true)]
    public void OrdinaryPropertyPreservesIdentityAndFlags(string name, bool isStatic)
    {
        var info = typeof(Properties).GetProperty(name)!;
        var provider = new Provider();
        var symbol = Create(info, provider);
        Assert.Same(info, symbol.GetPropertyInfo());
        Assert.Equal(name, symbol.Name);
        Assert.Equal(name, symbol.MetadataName);
        Assert.Equal(SymbolKind.Property, symbol.Kind);
        Assert.Equal(Accessibility.Public, symbol.DeclaredAccessibility);
        Assert.Equal(isStatic, symbol.IsStatic);
        Assert.Empty(symbol.ExplicitInterfaceImplementations);
        Assert.Equal(0, provider.PropertyReads);
        Assert.EndsWith("." + name, symbol.DocumentationMemberId);
    }

    [Theory]
    [InlineData(typeof(int))]
    [InlineData(typeof(string))]
    public void ExplicitGenericPropertyMatchesConstructedInterfaceAndCachesResult(Type argument)
    {
        var info = typeof(ExplicitProperties).GetProperties(BindingFlags.NonPublic | BindingFlags.Instance)
            .Single(property => property.PropertyType == argument);
        var provider = new Provider { ResolvedProperty = MetadataSymbolFixture.Make<PropertySymbol>(SymbolKind.Property, "Changed") };
        var symbol = Create(info, provider);
        Assert.Equal("Changed", symbol.Name);
        Assert.Equal(Accessibility.Private, symbol.DeclaredAccessibility);
        Assert.Same(provider.ResolvedProperty, Assert.Single(symbol.ExplicitInterfaceImplementations));
        Assert.Same(provider.ResolvedProperty, Assert.Single(symbol.ExplicitInterfaceImplementations));
        Assert.Equal(1, provider.PropertyReads);
        Assert.Equal(typeof(IProperties<>).MakeGenericType(argument), provider.LastProperty!.DeclaringType);
        Assert.Equal(argument, provider.LastProperty.PropertyType);
    }

    [Fact]
    public void UnresolvedExplicitPropertyIsOmittedAndCached()
    {
        var info = typeof(ExplicitProperties).GetProperties(BindingFlags.NonPublic | BindingFlags.Instance).First();
        var provider = new Provider();
        var symbol = Create(info, provider);
        Assert.Empty(symbol.ExplicitInterfaceImplementations);
        provider.ResolvedProperty = MetadataSymbolFixture.Make<PropertySymbol>(SymbolKind.Property, "Changed");
        Assert.Empty(symbol.ExplicitInterfaceImplementations);
        Assert.Equal(1, provider.PropertyReads);
    }

    [Fact]
    public void AccessorReferencesCanBePopulatedAndCleared()
    {
        var symbol = Create(typeof(Properties).GetProperty(nameof(Properties.Changed))!, new Provider());
        Assert.Null(symbol.GetMethod);
        Assert.Null(symbol.SetMethod);
        var add = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "get_Changed");
        var remove = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, "set_Changed");
        symbol.GetMethod = add;
        symbol.SetMethod = remove;
        Assert.Same(add, symbol.GetMethod);
        Assert.Same(remove, symbol.SetMethod);
        symbol.GetMethod = null;
        symbol.SetMethod = null;
        Assert.Null(symbol.GetMethod);
        Assert.Null(symbol.SetMethod);
    }

    [Fact]
    public void GeneratedVisitorsDispatchToProperty()
    {
        var symbol = Create(typeof(Properties).GetProperty(nameof(Properties.Changed))!, new Provider());
        var visitor = new Visitor();
        symbol.Accept(visitor);
        Assert.Same(symbol, visitor.Seen);
        Assert.Same(symbol, symbol.Accept(new ReturningVisitor()));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndexerParametersUseGetterOrDropSetterValue(bool getter)
    {
        var symbol = Create(typeof(Properties).GetProperty("Item")!, new Provider());
        var index = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "index");
        var value = MetadataSymbolFixture.Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        var method = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, getter ? "get_Item" : "set_Item");
        MetadataSymbolFixture.Set(method, "get_Parameters", getter
            ? ImmutableArray.Create(index) : ImmutableArray.Create(index, value));
        if (getter) symbol.GetMethod = method; else symbol.SetMethod = method;
        Assert.True(symbol.IsIndexer);
        Assert.Same(index, Assert.Single(symbol.Parameters));
        Assert.Same(index, Assert.Single(symbol.Parameters));
        Assert.Same(symbol, symbol.OriginalDefinition);
    }

    [Fact]
    public void RequiredAndAbsentExtensionMarkerMetadataArePreserved()
    {
        var symbol = Create(typeof(Properties).GetProperty(nameof(Properties.Required))!, new Provider());
        Assert.True(symbol.IsRequired);
        Assert.False(symbol.IsIndexer);
        Assert.Empty(symbol.Parameters);
        Assert.False(symbol.TryGetExtensionMarkerName(out var marker));
        Assert.Equal("", marker);
        Assert.False(symbol.TryGetExtensionMarkerName(out marker));
        Assert.Equal("", marker);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void AttributeImportCachesSuccessOrFailure(bool failure)
    {
        var type = MetadataSymbolFixture.Named("Attributes", "Example.MarkerAttribute");
        var ctor = MetadataSymbolFixture.Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        MetadataSymbolFixture.Set(ctor, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        MetadataSymbolFixture.Set(type, "GetMembers", ImmutableArray.Create<Symbol>(ctor));
        var provider = new Provider { AttributeType = type, ThrowOnAttribute = failure };
        var symbol = Create(typeof(Properties).GetProperty(nameof(Properties.Changed))!, provider);
        if (failure) Assert.Empty(symbol.GetAttributes());
        else Assert.Same(type, Assert.Single(symbol.GetAttributes()).AttributeClass);
        Assert.Equal(symbol.GetAttributes(), symbol.GetAttributes());
        Assert.Equal(1, provider.AttributeReads);
    }

    [Theory]
    [InlineData("System.Runtime.CompilerServices.ExtensionMarkerAttribute")]
    [InlineData("System.Runtime.CompilerServices.ExtensionMarkerNameAttribute")]
    public void ExtensionMarkerReadsSingleStringConstructorArgumentAndCachesIt(string attributeName)
    {
        // Define the metadata attribute without relying on compiler-reserved attribute usage.
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("PropertyMarker_" + Guid.NewGuid().ToString("N")), AssemblyBuilderAccess.RunAndCollect);
        var module = assembly.DefineDynamicModule("Fixture");
        var attribute = module.DefineType(attributeName, TypeAttributes.Public, typeof(Attribute));
        var constructor = attribute.DefineConstructor(MethodAttributes.Public, CallingConventions.Standard, [typeof(string)]);
        var il = constructor.GetILGenerator();
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Call, typeof(Attribute).GetConstructor(BindingFlags.Instance | BindingFlags.NonPublic, null, Type.EmptyTypes, null)!);
        il.Emit(OpCodes.Ret);
        var attributeType = attribute.CreateType()!;
        var owner = module.DefineType("PropertyOwner", TypeAttributes.Public);
        var property = owner.DefineProperty("Value", PropertyAttributes.None, typeof(int), Type.EmptyTypes);
        var getter = owner.DefineMethod("get_Value", MethodAttributes.Public | MethodAttributes.SpecialName, typeof(int), Type.EmptyTypes);
        il = getter.GetILGenerator();
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Ret);
        property.SetGetMethod(getter);
        property.SetCustomAttribute(new CustomAttributeBuilder(attributeType.GetConstructor([typeof(string)])!, ["Marker"]));
        var info = owner.CreateType()!.GetProperty("Value")!;
        var symbol = Create(info, new Provider());
        Assert.True(symbol.TryGetExtensionMarkerName(out var name));
        Assert.Equal("Marker", name);
        Assert.True(symbol.TryGetExtensionMarkerName(out name));
        Assert.Equal("Marker", name);
    }

    private static PEPropertySymbol Create(PropertyInfo info, Provider provider)
        => new(provider, info, MetadataSymbolFixture.Named("Properties", "Example.Properties"), []);

    private sealed class Provider : ReflectionPropertyTypeProvider
    {
        public NamedTypeSymbol? AttributeType { get; set; }
        public bool ThrowOnAttribute { get; set; }
        public int AttributeReads { get; private set; }

        public NamedTypeSymbol? GetTypeByMetadataName(string name)
        {
            AttributeReads++;
            if (ThrowOnAttribute) throw new InvalidOperationException("Unreadable attribute");
            return AttributeType;
        }

        public TypeSymbol? ResolveType(Type type) => null;

        public TypeSymbol ErrorTypeSymbol { get; } = MetadataSymbolFixture.Named("Properties", "Example.Error");
        public TypeSymbol? ResolvedType { get; set; }
        public PropertySymbol? ResolvedProperty { get; set; }
        public PropertyInfo? LastProperty { get; private set; }
        public int TypeReads { get; private set; }
        public int PropertyReads { get; private set; }

        public TypeSymbol? ResolveType(PropertyInfo info)
        {
            TypeReads++;
            return ResolvedType;
        }

        public PropertySymbol? ResolvePropertySymbol(PropertyInfo info)
        {
            PropertyReads++;
            LastProperty = info;
            return ResolvedProperty;
        }
    }

    private sealed class Visitor : SymbolVisitor
    {
        public PropertySymbol? Seen { get; private set; }
        public override void VisitProperty(PropertySymbol symbol) => Seen = symbol;
    }

    private sealed class ReturningVisitor : SymbolVisitor<PropertySymbol>
    {
        public override PropertySymbol VisitProperty(PropertySymbol symbol) => symbol;
    }

    public sealed class Properties
    {
        [Marker]
        public int Changed { get; set; }
        public static int StaticChanged { get; set; }
        public required int Required { get; init; }
        public int this[int index] { get => index; set { } }
    }

    public interface IProperties<T>
    {
        T Changed { get; set; }
    }

    public sealed class ExplicitProperties : IProperties<int>, IProperties<string>
    {
        int IProperties<int>.Changed { get; set; }
        string IProperties<string>.Changed { get; set; } = "";
    }

    public sealed class MarkerAttribute : Attribute;
}
