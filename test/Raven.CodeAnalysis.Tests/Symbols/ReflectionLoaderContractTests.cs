using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class ReflectionLoaderContractTests
{
    private sealed class NullableItems : List<string?>;

    private sealed class RequiredItems : List<string>;

    [Fact]
    public void BaseTypeAnnotationsAreSpecificToTheDerivedDeclaration()
    {
        var loader = CreateLoader();
        var nullable = loader.ResolveBaseType(typeof(NullableItems).GetTypeInfo());
        var required = loader.ResolveBaseType(typeof(RequiredItems).GetTypeInfo());

        Assert.NotNull(nullable);
        Assert.NotNull(required);
        Assert.False(nullable.IsNullable);
        Assert.True(nullable.TypeArguments.Single().IsNullable);
        Assert.False(required.TypeArguments.Single().IsNullable);
        Assert.Null(loader.ResolveBaseType(typeof(object).GetTypeInfo()));
    }

    [Theory]
    [InlineData(typeof(int))]
    [InlineData(typeof(string))]
    [InlineData(typeof(List<int>))]
    [InlineData(typeof(Dictionary<int, string>.Enumerator))]
    public void RepeatedClosedTypesRetainIdentity(Type type)
    {
        var loader = CreateLoader();
        var first = loader.ResolveType(type);
        Assert.NotNull(first);
        Assert.NotEqual(TypeKind.Error, first.TypeKind);
        Assert.Same(first, loader.ResolveType(type));
    }

    [Fact]
    public void NestedArgumentsRemainDistinct()
    {
        var loader = CreateLoader();
        var first = Assert.IsAssignableFrom<NamedTypeSymbol>(loader.ResolveType(typeof(Dictionary<int, string>.Enumerator)));
        var second = Assert.IsAssignableFrom<NamedTypeSymbol>(loader.ResolveType(typeof(Dictionary<int, bool>.Enumerator)));
        Assert.NotSame(first, second);
        Assert.Equal(SpecialType.System_String, first.ContainingType!.TypeArguments[1].SpecialType);
        Assert.Equal(SpecialType.System_Boolean, second.ContainingType!.TypeArguments[1].SpecialType);
    }

    [Theory]
    [InlineData(1)]
    [InlineData(2)]
    public void ArrayShapePreservesRankAndElement(int rank)
    {
        var loader = CreateLoader();
        var type = rank == 1 ? typeof(int[]) : typeof(int[,]);
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(loader.ResolveType(type));
        Assert.Equal(rank, array.Rank);
        Assert.Same(loader.ResolveType(typeof(int)), array.ElementType);
    }

    [Fact]
    public void PointerAndByRefShapesReuseResolvedElements()
    {
        var loader = CreateLoader();
        var pointerType = typeof(int).MakePointerType();
        var pointer = Assert.IsAssignableFrom<PointerTypeSymbol>(loader.ResolveType(pointerType));
        Assert.Same(loader.ResolveType(typeof(int)), pointer.PointedAtType);
        Assert.Same(pointer, loader.ResolveType(pointerType));
        var byRefType = typeof(int).MakeByRefType();
        var byRef = loader.ResolveType(byRefType);
        Assert.NotNull(byRef);
        Assert.Same(byRef, loader.ResolveType(byRefType));
    }

    [Fact]
    public void NullablePropertyPreservesUnderlyingReferenceType()
    {
        var loader = CreateLoader();
        var type = Assert.IsAssignableFrom<NullableTypeSymbol>(loader.ResolveType(typeof(Signatures).GetProperty(nameof(Signatures.Text))!));
        Assert.Equal(SpecialType.System_String, type.UnderlyingType.SpecialType);
    }

    [Fact]
    public void NamedTuplePropertyPreservesNamesAndElementNullability()
    {
        var loader = CreateLoader();
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(loader.ResolveType(typeof(Signatures).GetProperty(nameof(Signatures.Pair))!));
        Assert.Equal(new[] { "Name", "Count" }, type.TupleElements.Select(element => element.Name));
        Assert.IsAssignableFrom<NullableTypeSymbol>(type.TupleElements[0].Type);
        Assert.Equal(SpecialType.System_Int32, type.TupleElements[1].Type.SpecialType);
    }

    [Fact]
    public void NullableArrayElementsRetainMultidimensionalRank()
    {
        var loader = CreateLoader();
        var type = Assert.IsAssignableFrom<ArrayTypeSymbol>(loader.ResolveType(typeof(Signatures).GetProperty(nameof(Signatures.Grid))!));
        Assert.Equal(2, type.Rank);
        Assert.IsAssignableFrom<NullableTypeSymbol>(type.ElementType);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void InterfaceMetadataReaderCanOverrideOrDeferToReflection(bool defer)
    {
        var calls = 0;
        var loader = CreateLoader(_ =>
        {
            calls++;
            return defer ? default : [new DotNetInterfaceDeclaration(typeof(ICloneable), [], false)];
        });
        var interfaces = loader.ResolveInterfaces(typeof(Signatures).GetTypeInfo());
        Assert.Equal(1, calls);
        Assert.Equal(defer ? "IDisposable" : "ICloneable", Assert.Single(interfaces).Name);
    }

    [Theory]
    [InlineData((byte)1)]
    [InlineData((byte)2)]
    public void InterfaceRootNormalizationPreservesNullableArguments(byte rootFlag)
    {
        var loader = CreateLoader(_ => [new DotNetInterfaceDeclaration(typeof(IEnumerable<string>), [rootFlag, 2], false)]);
        var type = Assert.Single(loader.ResolveInterfaces(typeof(Signatures).GetTypeInfo()));
        Assert.Equal(TypeKind.Interface, type.TypeKind);
        Assert.IsAssignableFrom<NullableTypeSymbol>(Assert.Single(type.TypeArguments));
    }

    public sealed class Signatures : IDisposable
    {
        public void Dispose() { }

        public string? Text { get; set; }
        public (string? Name, int Count) Pair { get; set; }
        public string?[,] Grid { get; set; } = new string?[0, 0];
    }

    internal static ReflectionTypeLoader CreateLoader(Func<System.Reflection.TypeInfo, ImmutableArray<DotNetInterfaceDeclaration>>? readInterfaces = null)
    {
        var services = MetadataSymbolFixture.Make<ReflectionTypeServices>(SymbolKind.Assembly, "Services");
        var loader = new ReflectionTypeLoader(services, readInterfaces);
        var core = new PEAssemblySymbol(typeof(object).Assembly, []);
        var module = new PEModuleSymbol(loader, core, typeof(object).Module, [], []);
        core.AddModules(module);
        var error = MetadataSymbolFixture.Named("Error", "Example.Error");
        MetadataSymbolFixture.Set(error, "get_TypeKind", TypeKind.Error);
        MetadataSymbolFixture.Set(services, "get_ReferencedAssemblySymbols", new AssemblySymbol[] { core });
        MetadataSymbolFixture.Set(services, "get_GlobalNamespace", core.GlobalNamespace);
        MetadataSymbolFixture.Set(services, "get_Assembly", core);
        MetadataSymbolFixture.Set(services, "get_ErrorTypeSymbol", error);
        MetadataSymbolFixture.Set(services, "get_UsesModuleDeclarations", false);
        MetadataSymbolFixture.Set(services, "get_UsesStructuralFunctions", false);
        MetadataSymbolFixture.Set(services, "get_UsesSelectedObjectRoot", false);
        MetadataSymbolFixture.Set(services, "get_AreArrayInterfacesComplete", true);
        MetadataSymbolFixture.Set(services, "get_RuntimeIterationContract", null);
        MetadataSymbolFixture.Set(services, "get_RuntimeUnitContract", null);
        MetadataSymbolFixture.Set(services, "IsSelectedDeclaration", true);
        MetadataSymbolFixture.Set(services, "IsRuntimeArrayShape", false);
        MetadataSymbolFixture.Set(services, "GetMetadataSpecialType", new Func<object?[]?, object?>(args =>
            PESpecialTypeFacts.Classify(((Type)args![0]!).FullName, false)));
        MetadataSymbolFixture.Set(services, "GetTypeByMetadataName", new Func<object?[]?, object?>(args => core.GetTypeByMetadataName((string)args![0]!)));
        MetadataSymbolFixture.Set(services, "GetSpecialType", new Func<object?[]?, object?>(args =>
        {
            var special = (SpecialType)args![0]!;
            var name = special switch
            {
                SpecialType.System_Object => "System.Object",
                SpecialType.System_Array => "System.Array",
                SpecialType.System_Collections_Generic_IEnumerable_T => "System.Collections.Generic.IEnumerable`1",
                SpecialType.System_ValueTuple_T1 => "System.ValueTuple`1",
                SpecialType.System_ValueTuple_T2 => "System.ValueTuple`2",
                _ => special.ToString().Replace('_', '.')
            };
            return core.GetTypeByMetadataName(name) ?? error;
        }));
        MetadataSymbolFixture.Set(services, "CreateArrayTypeSymbol", new Func<object?[]?, object?>(args =>
            new ArrayTypeSymbolImplementation(core.GetType(typeof(Array)) as NamedTypeSymbol,
                (TypeSymbol)args![0]!, null, null, null, [], (int)args[1]!, (int?)args[2])));
        return loader;
    }
}
