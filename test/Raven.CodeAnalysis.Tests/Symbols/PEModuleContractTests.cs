using System.Collections.Immutable;
using System.Reflection;
using System.Reflection.Emit;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEModuleContractTests
{
    [Fact]
    public void RepeatedReflectionMissStillAllowsNamespaceAndConcreteTypeLookup()
    {
        var runtime = new CountingAssembly();
        var (_, module) = Create(runtime);
        var root = module.GlobalNamespace;

        Assert.Null(module.ResolveMetadataMember(root, "System.String"));
        Assert.Null(module.ResolveMetadataMember(root, "System.String"));
        Assert.Equal(1, runtime.Probes);

        var text = Assert.IsAssignableFrom<NamedTypeSymbol>(module.GetType(typeof(string)));
        Assert.Same(text, module.ResolveMetadataMember(root, "System.String"));
        var ns = Assert.IsAssignableFrom<NamespaceSymbol>(module.ResolveMetadataMember(root, "System"));
        Assert.Same(ns, module.ResolveMetadataMember(root, "System"));
        Assert.Equal(2, runtime.Probes);
    }

    [Fact]
    public void DynamicAssemblyCanDefineTypeAfterMiss()
    {
        var runtime = AssemblyBuilder.DefineDynamicAssembly(new AssemblyName("LateType"), AssemblyBuilderAccess.Run);
        var builder = runtime.DefineDynamicModule("main");
        var (assembly, _) = Create(runtime);
        Assert.Null(assembly.GetTypeByMetadataName("Fixture.Late"));
        builder.DefineType("Fixture.Late", TypeAttributes.Public).CreateType();
        Assert.Equal("Late", assembly.GetTypeByMetadataName("Fixture.Late")?.Name);
    }

    private sealed class CountingAssembly : Assembly
    {
        public int Probes { get; private set; }
        public override Module ManifestModule => typeof(string).Module;
        public override string FullName => typeof(string).Assembly.FullName!;
        public override AssemblyName GetName(bool copiedName) => typeof(string).Assembly.GetName(copiedName);
        public override Type[] GetTypes() => [typeof(string)];

        public override Type? GetType(string name, bool throwOnError, bool ignoreCase)
        {
            Probes++;
            return null;
        }
    }

    [Fact]
    public void DotNet_ClosedExtensionReceiverDoesNotRegisterAnotherNestedDefinition()
    {
        var framework = TargetFrameworkResolver.ResolveVersion("net11.0");
        var references = TargetFrameworkResolver.GetReferenceAssemblies(framework)
            .Append(typeof(BuilderReceiverFixture).Assembly.Location)
            .Select(MetadataReference.CreateFromFile).ToArray();
        var tree = SyntaxTree.ParseText("""
            import System.Collections.Immutable.*

            class Probe {
                func Create() -> ImmutableArray<string>.Builder => ImmutableArray.CreateBuilder<string>()
            }
            """);
        var compilation = Compilation.Create("BuilderConsumer", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var extensions = Assert.IsType<PENamedTypeSymbol>(
            compilation.GetTypeByMetadataName(typeof(BuilderReceiverFixture).FullName!));
        var receiver = extensions.GetExtensionReceiverType();
        Assert.NotNull(receiver);
        Assert.Equal(SpecialType.System_Int32, Assert.Single(receiver!.ContainingType!.TypeArguments).SpecialType);
        var owner = compilation.GetTypeByMetadataName("System.Collections.Immutable.ImmutableArray`1")!;
        Assert.Single(owner.GetMembers("Builder").OfType<NamedTypeSymbol>());
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Fact]
    public void NamespacePathsAreInternedWithinTheModule()
    {
        var (_, module) = Create(typeof(string).Assembly);
        Assert.Same(module.GlobalNamespace, module.GetOrCreateNamespaceSymbol(null));
        Assert.Same(module.GlobalNamespace, module.GetOrCreateNamespaceSymbol(""));
        var parent = module.GetOrCreateNamespaceSymbol("Example");
        var nested = module.GetOrCreateNamespaceSymbol("Example.Nested");
        Assert.Same(nested, module.GetOrCreateNamespaceSymbol("Example.Nested"));
        Assert.Same(parent, nested.ContainingNamespace);
        Assert.Same(module, nested.ContainingModule);
    }

    [Fact]
    public void RuntimeAndMetadataLookupShareTypeIdentity()
    {
        var (assembly, module) = Create(typeof(string).Assembly);
        var type = module.GetType(typeof(string));
        Assert.NotNull(type);
        Assert.Same(type, module.GetType(typeof(string)));
        Assert.Same(type, assembly.GetTypeByMetadataName("System.String"));
        Assert.Same(type, module.ResolveMetadataMember(module.GetOrCreateNamespaceSymbol("System"), "String"));
    }

    [Fact]
    public void MetadataLookupPreservesModuleOrderAndReplacement()
    {
        var assembly = new PEAssemblySymbol(typeof(string).Assembly, []);
        Assert.Null(assembly.GetTypeByMetadataName("System.String"));
        var first = new PEModuleSymbol(Provider(), assembly, typeof(string).Module, [], []);
        var second = new PEModuleSymbol(Provider(), assembly, typeof(string).Module, [], []);
        assembly.AddModules(first, second);
        var firstType = first.GetType(typeof(string));
        var secondType = second.GetType(typeof(string));
        Assert.NotSame(firstType, secondType);
        Assert.Same(firstType, assembly.GetTypeByMetadataName("System.String"));
        Assert.Null(assembly.GetTypeByMetadataName("System"));
        Assert.Null(assembly.GetTypeByMetadataName("Missing.Type"));

        assembly.AddModules(second, first);
        Assert.Same(secondType, assembly.GetTypeByMetadataName("System.String"));
        assembly.AddModules();
        Assert.Null(assembly.GetTypeByMetadataName("System.String"));
    }

    [Theory]
    [InlineData("System.List<int>")]
    [InlineData("System.Tuple<int,string>")]
    [InlineData("System.String, System.Private.CoreLib")]
    [InlineData("")]
    public void DisplayNamesAreNotSentToReflection(string name)
    {
        var (_, module) = Create(typeof(string).Assembly);
        Assert.Null(module.ResolveMetadataMember(module.GlobalNamespace, name));
    }

    [Fact]
    public void IndirectAssemblyFallbackComesFromProvider()
    {
        var (referenced, _) = Create(typeof(string).Assembly);
        var provider = Provider();
        var reads = 0;
        MetadataSymbolFixture.Set(provider, "get_ReferencedAssemblySymbols", new Func<object?[]?, object?>(_ =>
        {
            reads++;
            return new AssemblySymbol[] { referenced };
        }));
        var (_, module) = Create(typeof(PEModuleContractTests).Assembly, provider);
        Assert.Same(referenced.GetType(typeof(string)), module.GetType(typeof(string)));
        Assert.Equal(1, reads);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void PointerAndByRefResolutionBelongToTheProvider(bool pointer)
    {
        var provider = Provider();
        var runtimeType = pointer ? typeof(int).MakePointerType() : typeof(int).MakeByRefType();
        var result = MetadataSymbolFixture.Named("Resolved", "Fixture.Resolved");
        var reads = 0;
        MetadataSymbolFixture.Set(provider, "ResolveType", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(runtimeType, args![0]);
            reads++;
            return result;
        }));
        var (_, module) = Create(typeof(string).Assembly, provider);
        Assert.Same(result, module.GetType(runtimeType));
        Assert.Equal(1, reads);
    }

    [Fact]
    public void AssemblyModuleReplacementRefreshesGlobalNamespace()
    {
        var (assembly, module) = Create(typeof(string).Assembly);
        Assert.Same(module.GlobalNamespace, assembly.GlobalNamespace);
        var replacement = new PEModuleSymbol(Provider(), assembly, typeof(string).Module, [], []);
        assembly.AddModules(null, replacement);
        Assert.Same(replacement.GlobalNamespace, assembly.GlobalNamespace);
        Assert.Same(replacement, Assert.Single(assembly.Modules));
    }

    [Fact]
    public void AssemblyTypeLookupContinuesAfterAModuleMiss()
    {
        var (referenced, _) = Create(typeof(string).Assembly);
        var (assembly, first) = Create(typeof(PEModuleContractTests).Assembly);
        var second = new PEModuleSymbol(Provider(), assembly, typeof(PEModuleContractTests).Module, [], [referenced]);
        assembly.AddModules(first, second);
        Assert.Null(first.GetType(typeof(string)));
        Assert.Same(referenced.GetType(typeof(string)), assembly.GetType(typeof(string)));
    }

    [Theory]
    [InlineData(1, true)]
    [InlineData(2, false)]
    public void CachedTypesRespectAssemblyVersion(int secondVersion, bool equivalent)
    {
        var firstType = CreateVersionedType(1);
        var secondType = CreateVersionedType(secondVersion);
        var (referenced, _) = Create(secondType.Assembly);
        var provider = Provider();
        MetadataSymbolFixture.Set(provider, "get_ReferencedAssemblySymbols", new AssemblySymbol[] { referenced });
        var (_, module) = Create(firstType.Assembly, provider);
        var first = module.GetType(firstType);
        var second = module.GetType(secondType);
        Assert.NotNull(first);
        Assert.NotNull(second);
        if (equivalent)
            Assert.Same(first, second);
        else
        {
            Assert.NotSame(first, second);
            Assert.Same(referenced.GetType(secondType), second);
        }
    }

    private static Type CreateVersionedType(int version)
    {
        var assembly = AssemblyBuilder.DefineDynamicAssembly(
            new AssemblyName("ModuleCacheIdentity") { Version = new Version(version, 0, 0, 0) }, AssemblyBuilderAccess.Run);
        return assembly.DefineDynamicModule("main").DefineType("Fixture.Item", TypeAttributes.Public).CreateType()!;
    }

    [Fact]
    public void AssemblyPathIgnoresMissingUpdates()
    {
        var assembly = new PEAssemblySymbol(typeof(string).Assembly, [], "first");
        assembly.SetAssemblyPath(null);
        assembly.SetAssemblyPath(" ");
        Assert.Equal("first", assembly.AssemblyPath);
        assembly.SetAssemblyPath("second");
        Assert.Equal("second", assembly.AssemblyPath);
    }

    private static ReflectionModuleTypeProvider Provider()
    {
        var provider = MetadataSymbolFixture.Make<ReflectionModuleTypeProvider>(SymbolKind.Module, "Provider");
        MetadataSymbolFixture.Set(provider, "get_UsesModuleDeclarations", false);
        MetadataSymbolFixture.Set(provider, "GetMetadataSpecialType", SpecialType.None);
        MetadataSymbolFixture.Set(provider, "IsSelectedDeclaration", true);
        MetadataSymbolFixture.Set(provider, "get_ReferencedAssemblySymbols", Array.Empty<AssemblySymbol>());
        return provider;
    }

    private static (PEAssemblySymbol Assembly, PEModuleSymbol Module) Create(Assembly runtime, ReflectionModuleTypeProvider? provider = null)
    {
        var assembly = new PEAssemblySymbol(runtime, []);
        var module = new PEModuleSymbol(provider ?? Provider(), assembly, runtime.ManifestModule, [], []);
        assembly.AddModules(module);
        return (assembly, module);
    }
}

internal static class BuilderReceiverFixture
{
    public static int Size(this ImmutableArray<int>.Builder builder) => builder.Count;
}
