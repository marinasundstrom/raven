using System.Reflection;
using System.Reflection.Emit;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEMetadataAssemblyStateContractTests
{
    [Fact]
    public void AssemblySymbolsShareOneDeferredIndexAcrossConcurrentReaders()
    {
        var assembly = new FailingAssembly(new TypeLoadException());
        var first = new PEAssemblySymbol(assembly, []);
        var second = new PEAssemblySymbol(assembly, []);
        Assert.Equal(0, assembly.LoadCount);

        var results = new PEMetadataAssemblyState[16];
        Parallel.For(0, results.Length, i => results[i] = (i % 2 == 0 ? first : second).MetadataState);

        Assert.All(results, state => Assert.Same(first.MetadataState, state));
        Assert.Same(first.MetadataState, PEMetadataAssemblyState.Create(assembly));
        Assert.Equal(1, assembly.LoadCount);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void FileAndReflectionPathsAgreeOnExtensionContainers(bool reflectionFallback)
    {
        var original = typeof(PEStateExtensions).Assembly;
        var assembly = reflectionFallback ? Assembly.Load(File.ReadAllBytes(original.Location)) : original;
        var container = assembly.GetType(typeof(PEStateExtensions).FullName!)!;
        var state = PEMetadataAssemblyState.Create(assembly);
        var ns = container.Namespace!;

        Assert.Same(state, PEMetadataAssemblyState.Create(assembly));
        Assert.Equal<Type>([container], state.GetExtensionMethodContainers(ns, "StateProbe"));
        Assert.Equal<Type>([container], PEMetadataAssemblyState.GetExtensionMethodContainers(assembly, ns, "StateProbe"));
        Assert.Empty(state.GetExtensionMethodContainers(ns, "stateprobe"));
        Assert.Empty(state.GetExtensionMethodContainers(ns, "OrdinaryMethod"));
        Assert.Empty(PEMetadataAssemblyState.GetExtensionMethodContainers(assembly, ns + ".Missing", "StateProbe"));
        Assert.Equal<Type>([container], state.GetTopLevelTypes(ns, container.Name));
    }

    [Fact]
    public void DynamicAssemblyFindsMarkedConversionAndDeduplicatesExtensionOverloads()
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("PEStateDynamic"), AssemblyBuilderAccess.Run);
        var module = assembly.DefineDynamicModule("main");
        var builder = module.DefineType("Extensions.Container", TypeAttributes.Public | TypeAttributes.Abstract | TypeAttributes.Sealed);
        var marker = new CustomAttributeBuilder(typeof(ExtensionAttribute).GetConstructor(Type.EmptyTypes)!, []);
        foreach (var parameter in new[] { typeof(int), typeof(string) })
        {
            var method = builder.DefineMethod("Extend", MethodAttributes.Public | MethodAttributes.Static, typeof(void), [parameter]);
            method.SetCustomAttribute(marker);
            method.GetILGenerator().Emit(OpCodes.Ret);
        }
        var conversion = builder.DefineMethod("op_Implicit", MethodAttributes.Public | MethodAttributes.Static | MethodAttributes.SpecialName, typeof(int), [typeof(string)]);
        conversion.SetCustomAttribute(marker);
        var body = conversion.GetILGenerator();
        body.Emit(OpCodes.Ldc_I4_0);
        body.Emit(OpCodes.Ret);
        var container = builder.CreateType()!;
        var state = PEMetadataAssemblyState.Create(assembly);

        Assert.Equal<Type>([container], state.GetExtensionMethodContainers("Extensions", "Extend"));
        Assert.Equal<Type>([container], PEMetadataAssemblyState.GetExtensionMethodContainers(assembly, "Extensions", "Extend"));
        Assert.Equal<Type>([container], state.GetExtensionConversionContainers());
        Assert.Equal<Type>([container], state.GetExtensionConversionContainers());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ConversionContainersIncludeNestedMetadataTypes(bool reflectionFallback)
    {
        var path = Path.Combine(Path.GetTempPath(), "PEState-" + Guid.NewGuid() + ".dll");
        try
        {
            using (var image = Mono.Cecil.AssemblyDefinition.CreateAssembly(
                new Mono.Cecil.AssemblyNameDefinition("PEState" + Guid.NewGuid().ToString("N"), new Version(1, 0)),
                "main", Mono.Cecil.ModuleKind.Dll))
            {
                var module = image.MainModule;
                var outer = new Mono.Cecil.TypeDefinition("Extensions", "Outer",
                    Mono.Cecil.TypeAttributes.Public, module.TypeSystem.Object);
                module.Types.Add(outer);
                var nested = new Mono.Cecil.TypeDefinition("", "Nested",
                    Mono.Cecil.TypeAttributes.NestedPublic, module.TypeSystem.Object);
                outer.NestedTypes.Add(nested);
                foreach (var container in new[] { outer, nested })
                {
                    var method = new Mono.Cecil.MethodDefinition("op_Implicit",
                        Mono.Cecil.MethodAttributes.Public | Mono.Cecil.MethodAttributes.Static | Mono.Cecil.MethodAttributes.SpecialName,
                        module.TypeSystem.Int32);
                    method.Parameters.Add(new Mono.Cecil.ParameterDefinition(module.TypeSystem.String));
                    method.CustomAttributes.Add(new Mono.Cecil.CustomAttribute(
                        module.ImportReference(typeof(ExtensionAttribute).GetConstructor(Type.EmptyTypes)!)));
                    method.Body.Instructions.Add(Mono.Cecil.Cil.Instruction.Create(Mono.Cecil.Cil.OpCodes.Ldc_I4_0));
                    method.Body.Instructions.Add(Mono.Cecil.Cil.Instruction.Create(Mono.Cecil.Cil.OpCodes.Ret));
                    container.Methods.Add(method);
                }
                image.Write(path);
            }
            var assembly = reflectionFallback ? Assembly.Load(File.ReadAllBytes(path)) : Assembly.LoadFile(path);
            var expected = new[] { assembly.GetType("Extensions.Outer")!, assembly.GetType("Extensions.Outer+Nested")! };
            Assert.Equal<Type>(expected, PEMetadataAssemblyState.Create(assembly).GetExtensionConversionContainers());
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Fact]
    public void PartialTypeLoadKeepsAvailableTypes()
    {
        var type = typeof(PEStateExtensions);
        var assembly = new FailingAssembly(new ReflectionTypeLoadException([type, null], [new TypeLoadException()]));
        var state = PEMetadataAssemblyState.Create(assembly);
        Assert.Equal<Type>([type], state.GetTopLevelTypes(type.Namespace!));
        Assert.Equal(1, assembly.LoadCount);
        Assert.Same(state, PEMetadataAssemblyState.Create(assembly));
        Assert.Equal(1, assembly.LoadCount);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    public void UnavailableTypesProduceAnEmptyIndex(int kind)
    {
        Exception failure = kind switch
        {
            0 => new BadImageFormatException(),
            1 => new FileNotFoundException(),
            2 => new NotSupportedException(),
            _ => new TypeLoadException()
        };
        var state = PEMetadataAssemblyState.Create(new FailingAssembly(failure));
        Assert.Empty(state.GetTopLevelTypes(""));
        Assert.Empty(state.GetTypesBySimpleName("Missing", 0));
        Assert.True(state.NamespaceExists(""));
        Assert.Empty(state.GetExtensionConversionContainers());
    }

    private sealed class FailingAssembly(Exception failure) : Assembly
    {
        public int LoadCount { get; private set; }
        public override string Location => "";
        public override Type[] GetTypes()
        {
            LoadCount++;
            throw failure;
        }
    }
}

public static class PEStateExtensions
{
    public static void StateProbe(this int value) { }
    public static void StateProbe(this string value) { }
    public static void OrdinaryMethod(int value) { }
}
