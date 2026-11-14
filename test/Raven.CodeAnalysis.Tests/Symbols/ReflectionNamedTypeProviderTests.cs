using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class ReflectionNamedTypeProviderTests
{
    [Theory]
    [InlineData(typeof(int), SpecialType.System_Int32, 0)]
    [InlineData(typeof(System.Runtime.CompilerServices.IAsyncStateMachine), SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine, 0)]
    [InlineData(typeof(int[]), SpecialType.System_Array, 1)]
    [InlineData(typeof(ReflectionNamedTypeProviderTests), SpecialType.None, 1)]
    public void ClassificationReadsAssemblyOnceAndDefersArrayFallback(Type type, SpecialType expected, int arrayReads)
    {
        var compilation = Compilation.Create("TypeProvider", [], []);
        ReflectionNamedTypeProvider provider = new ReflectionTypeLoader(compilation);
        var reflected = new ObservedType(type);
        Assert.Equal(expected, provider.GetMetadataSpecialType(reflected));
        Assert.Equal(1, reflected.AssemblyReads);
        Assert.Equal(arrayReads, reflected.ArrayReads);
        Assert.Same(compilation, provider.Intrinsics);
        Assert.Null(provider.RuntimeIterationContract);
        Assert.True(provider.AreArrayInterfacesComplete);
    }

    [Theory]
    [InlineData("NeoCLR.CoreProbe", true, SpecialType.System_ValueTuple_T2)]
    [InlineData("NeoCLR.CoreProbe", false, SpecialType.None)]
    [InlineData("Ordinary", true, SpecialType.None)]
    public void CliTupleCompatibilityRetainsAssemblyAndValueTypeGuards(string assemblyName, bool valueType, SpecialType expected)
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName(assemblyName), AssemblyBuilderAccess.RunAndCollect);
        var builder = assembly.DefineDynamicModule("Fixture").DefineType("System.Tuple`2", TypeAttributes.Public,
            valueType ? typeof(ValueType) : typeof(object));
        builder.DefineGenericParameters("T1", "T2");
        ReflectionNamedTypeProvider provider = new ReflectionTypeLoader(Compilation.Create("TypeProvider", [], []));
        Assert.Equal(expected, provider.GetMetadataSpecialType(builder.CreateType()!));
    }

    private sealed class ObservedType(Type type) : TypeDelegator(type)
    {
        public int AssemblyReads { get; private set; }
        public int ArrayReads { get; private set; }
        public override Assembly Assembly { get { AssemblyReads++; return base.Assembly; } }
        protected override bool IsArrayImpl() { ArrayReads++; return base.IsArrayImpl(); }
    }
}
