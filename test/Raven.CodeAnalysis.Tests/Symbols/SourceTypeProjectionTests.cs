using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class SourceTypeProjectionTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNetSkipsSourceTypeAndArrayProjections()
    {
        var compilation = Compilation.Create("Core");
        var type = Named("Core", "System.Object");
        Assert.Equal(SpecialType.None, compilation.GetSourceTypeSpecialType(new DotNetRuntimeContract(compilation.Options), type));
        Assert.Null(compilation.GetArrayShape(Make<TypeConstructionServices>(SymbolKind.Assembly, "Services"),
            type, Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array)));
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("System.Runtime.CompilerServices", "AsyncStateMachine", SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine)]
    [InlineData("System.Concurrency.Tasks", "Task`1", SpecialType.System_Threading_Tasks_Task_T)]
    [InlineData("System.Runtime.CompilerServices", "AsyncTaskMethodBuilder`1", SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T)]
    [InlineData("System.Threading.Tasks", "Task`1", SpecialType.None)]
    [InlineData("System.Concurrency.Tasks", "Task", SpecialType.None)]
    public void NeoClrAsyncRequiresExplicitTopLevelOwner(string ns, string name, SpecialType expected)
    {
        var imports = new MetadataImportOptions("Core").WithNativeMetadata();
        var type = Named("Async", ns + "." + name);
        Set(type.ContainingNamespace!, "ToMetadataName", ns);
        Set(type, "get_ContainingAssembly", null);
        Assert.Equal(SpecialType.None, Classify(imports));

        var selected = imports.WithAsyncAssemblyName("Async");
        Set(type, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Other"));
        Assert.Equal(SpecialType.None, Classify(selected));
        Set(type, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Async"));
        Assert.Equal(expected, Classify(selected));
        Set(type, "get_ContainingType", Named("Async", "Outer"));
        Assert.Equal(SpecialType.None, Classify(selected));

        SpecialType Classify(MetadataImportOptions options)
        {
            var compilation = Compilation.Create("Async", CompilationOptions.NeoCLR.WithMetadataImportOptions(options));
            return compilation.GetSourceTypeSpecialType(new NeoClrCliRuntimeContract(compilation.Options), type);
        }
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrArrayShapeRequiresVectorAndSelectedGenericClass()
    {
        var options = CompilationOptions.NeoCLR.WithMetadataImportOptions(
            new MetadataImportOptions("Core", null, null, true).WithNativeMetadata().WithSourceCore())
            .WithRuntimeIterationContract(new RuntimeIterationContract("Core", "Iterable", "Iterator", ArrayShapeTypeName: "Shape`1"));
        var compilation = Compilation.Create("Core", options);
        var services = Make<TypeConstructionServices>(SymbolKind.Assembly, "Services");
        var source = Named("Core", "System.Array");
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "Array", TypeKind.Array);
        var element = Named("Core", "Element");
        Set(array, "get_ElementType", element);
        Set(array, "get_Rank", 1);
        Assert.Null(compilation.GetArrayShape(services, source, array));
        Set(source, "get_SpecialType", SpecialType.System_Array);
        Set(array, "get_Rank", 2);
        Assert.Null(compilation.GetArrayShape(services, source, array));

        Set(array, "get_Rank", 1);
        var shape = Named("Core", "Shape`1");
        Set(services, "GetTypeByMetadataName", (Func<object?[]?, object?>)(args =>
        {
            Assert.Equal("Shape`1", args![0]);
            return shape;
        }));
        Set(shape, "get_Arity", 2);
        Assert.Null(compilation.GetArrayShape(services, source, array));
        Set(shape, "get_Arity", 1);
        Set(shape, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Other"));
        Assert.Null(compilation.GetArrayShape(services, source, array));
        Set(shape, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Core"));
        var constructed = Named("Core", "Shape");
        Set(shape, "Construct", (Func<object?[]?, object?>)(args =>
        {
            Assert.Same(element, Assert.Single((TypeSymbol[])args![0]!));
            return constructed;
        }));
        Assert.Same(constructed, compilation.GetArrayShape(services, source, array));
    }
}
