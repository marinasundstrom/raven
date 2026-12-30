using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

public sealed class SourceObjectRootContractTests
{
    private static CompilationOptions SourceCoreOptions() => CompilationOptions.NeoCLR.WithMetadataImportOptions(
        new MetadataImportOptions("Core", null, null, true).WithNativeMetadata().WithSourceCore());

    [Fact, Trait("Target", "DotNet")]
    public void DotNetDoesNotPromoteSourceDeclarationsToCoreTypes()
    {
        var compilation = Compilation.Create("Core");
        var type = Named("Core", "System.Object");
        Set(type, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Core"));
        Assert.Equal(SpecialType.None, compilation.GetSourceCoreSpecialType(new DotNetRuntimeContract(compilation.Options), type));
        Assert.False(compilation.IsSelectedObjectRoot(type));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrSourceCoreUsesTheSelectedRuntimeNamesAndOwnership()
    {
        var compilation = Compilation.Create("Core", SourceCoreOptions());
        var runtime = new NeoClrCliRuntimeContract(compilation.Options);
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Core");
        var expected = new Dictionary<string, SpecialType>(StringComparer.Ordinal);
        foreach (var special in Enum.GetValues<SpecialType>())
        {
            if (special is not (SpecialType.None or SpecialType.System_Unit))
                expected.TryAdd(runtime.GetSpecialTypeMetadataName(special), special);
        }

        Parallel.ForEach(expected, entry =>
        {
            var type = Named("Core", entry.Key);
            Set(type, "get_ContainingAssembly", assembly);
            Assert.Equal(entry.Value, compilation.GetSourceCoreSpecialType(runtime, type));
        });

        var character = Named("Core", "System.Character");
        Set(character, "get_ContainingAssembly", assembly);
        Assert.Equal(SpecialType.System_Char, compilation.GetSourceCoreSpecialType(runtime, character));
        Set(character, "get_ContainingAssembly", Make<AssemblySymbol>(SymbolKind.Assembly, "Other"));
        Assert.Equal(SpecialType.None, compilation.GetSourceCoreSpecialType(runtime, character));
        Set(character, "get_ContainingAssembly", assembly);
        Set(character, "get_ContainingType", Named("Core", "Outer"));
        Assert.Equal(SpecialType.None, compilation.GetSourceCoreSpecialType(runtime, character));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrSourceRootRepairsProvisionalBasesAndPreservesExplicitOnes()
    {
        var tree = SyntaxTree.ParseText("class A {}\nclass B {}\nclass C {}\nclass D {}\nclass E {}\nclass F {}");
        var compilation = Compilation.Create("Core", [tree], SourceCoreOptions());
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Core");
        var scope = Make<Symbol>(SymbolKind.Namespace, "System");
        var provisional = Named("Seed", "System.Object");
        Set(provisional, "get_SpecialType", SpecialType.System_Object);
        var root = new SourceNamedTypeSymbol("Object", provisional, TypeKind.Class, scope, null, null, [], [],
            isAbstract: true, declaredAccessibility: Accessibility.Public);
        var value = Named("Core", "System.ValueType");
        var enumeration = Named("Core", "System.Enum");
        var explicitBase = Named("Core", "Explicit");
        var lookups = new List<string>();
        Set(assembly, "GetTypeByMetadataName", (Func<object?[]?, object?>)(args =>
        {
            var name = (string)args![0]!;
            lookups.Add(name);
            return name switch
            {
                "System.Object" => root,
                "System.ValueType" => value,
                "System.Enum" => enumeration,
                _ => throw new InvalidOperationException(name)
            };
        }));
        var nodes = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().ToArray();
        var a = Register(0, TypeKind.Class, provisional);
        var b = Register(1, TypeKind.Class, null);
        var c = Register(2, TypeKind.Class, explicitBase);
        var d = Register(3, TypeKind.Struct, null);
        var e = Register(4, TypeKind.Struct, null);
        var f = Register(5, TypeKind.Enum, null);

        compilation.BindSourceObjectRoot(assembly);
        Assert.True(compilation.IsSelectedObjectRoot(root));
        Assert.Null(root.BaseType);
        Assert.Null(compilation.ValidateSourceObjectRoot());
        Assert.Same(root, a.BaseType);
        Assert.Same(root, b.BaseType);
        Assert.Same(explicitBase, c.BaseType);
        Assert.Same(value, d.BaseType);
        Assert.Same(value, e.BaseType);
        Assert.Same(enumeration, f.BaseType);
        Assert.Equal(3, lookups.Count);

        _ = new SourceFieldSymbol("state", value, false, false, false, null, root, root, null, [], []);
        Assert.NotNull(compilation.ValidateSourceObjectRoot());

        SourceNamedTypeSymbol Register(int index, TypeKind kind, NamedTypeSymbol? baseType)
        {
            var node = nodes[index];
            var type = new SourceNamedTypeSymbol(node.Identifier.ValueText, baseType, kind, scope, null, null, [], []);
            compilation.RegisterDeclaredTypeSymbol(node, type);
            return type;
        }
    }
}
