using System.Reflection;

using NeoCLR.Metadata.Experimental.Model;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;
using Raven.CodeAnalysis.Syntax;

using AssemblyBuilder = NeoCLR.Metadata.Experimental.Model.AssemblyBuilder;
using AssemblyDefinition = NeoCLR.Metadata.Experimental.Model.AssemblyDefinition;

namespace NeoClrMetadataProbe;

internal static class NativeMethodFinalityChecks
{
    internal static void Run(string projectPath, string corePath)
    {
        var provider = new NeoClrProjectMetadataProvider();
        var workspace = RavenWorkspace.Create(projectSystemService: new MsBuildProjectSystemService(
            RavenProjectConventions.Default, false, null, "net10.0", metadataProvider: provider));
        var id = workspace.OpenProject(projectPath);
        var project = workspace.GetCompilation(id);
        var core = AssemblyDefinition.ReadExtendedCliAssembly(File.ReadAllBytes(corePath)).Identity;
        var reference = NeoClrMetadataReference.ReadAssembly(Build(core));
        var compilation = Compilation.Create("FinalityConsumer", [], project.References.Append(reference).ToArray(), project.Options);
        var box = compilation.GetTypeByMetadataName("Example.Box`1") ?? throw new Exception("Box missing");
        var integer = compilation.GetSpecialType(SpecialType.System_Int32);
        var host = typeof(object).Assembly.GetName();
        var clr = Assembly.Load(Build(new(host.Name!, host.Version!))).GetType("Example.Box`1")!;
        foreach (var owner in new[] { box, (INamedTypeSymbol)box.Construct(integer) })
        {
            foreach (var name in new[] { "Apply", "Ordinary", "Overridable", "get_Count" })
            {
                var method = name == "get_Count"
                    ? owner.GetMembers("Count").OfType<IPropertySymbol>().Single().GetMethod!
                    : owner.GetMembers(name).OfType<IMethodSymbol>().Single();
                var reflected = clr.GetMethod(name)!;
                Check(method.IsFinal == reflected.IsFinal && method.IsVirtual == reflected.IsVirtual,
                    owner.ToDisplayString() + "." + name + " differs from CLR final/virtual flags");
            }
            var apply = owner.GetMembers("Apply").OfType<IMethodSymbol>().Single();
            Check(apply.IsFinal && apply.Construct(integer).IsFinal, "generic method finality lost");
            Check(owner.GetMembers("Count").OfType<IPropertySymbol>().Single().GetMethod!.IsFinal,
                "property getter finality lost");
        }
        var declaration = compilation.GetTypeByMetadataName("Example.Contract")!.GetMembers("Apply").OfType<IMethodSymbol>().Single();
        Check(declaration.IsAbstract && declaration.IsVirtual && !declaration.IsFinal, "interface declaration flags changed");
        var list = compilation.GetTypeByMetadataName("System.Collections.ArrayList`1") ?? throw new Exception("ArrayList missing");
        foreach (var owner in new[] { list, (INamedTypeSymbol)list.Construct(integer) })
        {
            var count = owner.GetMembers("Count").OfType<IPropertySymbol>().Single().GetMethod!;
            var capacity = owner.GetMembers("Capacity").OfType<IPropertySymbol>().Single().GetMethod!;
            Check(count.IsVirtual && count.IsFinal && !capacity.IsVirtual && !capacity.IsFinal,
                "production ArrayList Count/Capacity flags differ");
        }
        var map = compilation.GetTypeByMetadataName("System.Collections.HashMap`2") ?? throw new Exception("HashMap missing");
        var find = map.GetMembers("Find").OfType<IMethodSymbol>().Single();
        Check(find.IsVirtual && find.IsFinal && !find.IsAbstract, "production HashMap.Find finality differs");
        var source = SyntaxTree.ParseText("""
            module FinalityConsumer
            import System.Collections.*

            public func Read(items: HashMap<int, int>) -> System.Optional<int> => items.Find(7)
            """);
        var consumer = Compilation.Create("FinalityConsumer", [source], project.References.ToArray(), project.Options);
        using var output = new MemoryStream();
        var result = consumer.Emit(output, null, new EmitOptions().WithBackend(
            provider.GetConfiguration(projectPath).CreateEmissionBackend("FinalityConsumer")));
        Check(result.Success, string.Join("\n", result.Diagnostics.Select(d => d.ToString())));
        Check(output.Length > 0, "final virtual call emitted no image");
        Console.WriteLine("PASS native finality import, CLR controls, generic owner/method projection, production properties and final virtual call emission");
    }

    internal static void RunGeneric(string projectPath)
    {
        var provider = new NeoClrProjectMetadataProvider();
        var workspace = RavenWorkspace.Create(projectSystemService: new MsBuildProjectSystemService(
            RavenProjectConventions.Default, false, null, "net10.0", metadataProvider: provider));
        var id = workspace.OpenProject(projectPath);
        var project = workspace.GetCompilation(id);
        foreach (var name in new[] { "Neo.Logging.NullLogger", "Neo.Logging.NullLogger`1" })
        {
            var owner = project.GetTypeByMetadataName(name) ?? throw new Exception(name + " missing");
            var method = owner.GetMembers("BeginScope").OfType<IMethodSymbol>().Single();
            Check(method.Arity == 1 && method.IsVirtual && method.IsFinal && !method.IsOverride && !method.IsAbstract,
                name + ".BeginScope must be a final generic interface implementation");
        }
        var source = SyntaxTree.ParseText("""
            module GenericFinalConsumer
            import System.*
            import Neo.Logging.*

            public func Concrete() -> Disposable? => NullLogger.Instance.BeginScope<int>(42)
            public func Constructed() -> Disposable? => NullLogger<int>.Instance.BeginScope<int>(42)
            public func Contract(logger: Logger) -> Disposable? => logger.BeginScope<int>(42)
            """);
        var consumer = Compilation.Create("GenericFinalConsumer", [source], project.References.ToArray(), project.Options);
        using var output = new MemoryStream();
        var result = consumer.Emit(output, null, new EmitOptions().WithBackend(
            provider.GetConfiguration(projectPath).CreateEmissionBackend("GenericFinalConsumer")));
        Check(result.Success, string.Join("\n", result.Diagnostics.Select(d => d.ToString())));
        Check(output.Length > 0, "generic final consumer emitted no image");
        Console.WriteLine("PASS generic final implementation calls on ordinary/constructed owners and interface dispatch");
    }

    private static byte[] Build(AssemblyIdentity core)
    {
        var graph = new AssemblyBuilder(new("FinalityImport", new(1, 0, 0, 0)), core);
        var contract = graph.AddInterface("Example", "Contract");
        var parameter = SignatureType.MethodParameter(0);
        contract.AddInterfaceMethod("Apply", new(parameter, [parameter], ["U"]));
        var read = contract.AddInterfaceMethod("get_Count", new(PrimitiveType.Int32, []));
        contract.AddProperty("Count", PrimitiveType.Int32, read);
        var box = graph.AddGenericClass("Example", "Box", ["T"]);
        box.AddInterfaceImplementation(contract);
        var apply = box.AddInstanceMethod("Apply", new(parameter, [parameter], ["U"]));
        apply.LoadArgument(1); apply.Return();
        var getter = box.AddInstanceMethod("get_Count", new(PrimitiveType.Int32, []));
        getter.LoadConstant(42); getter.Return();
        box.AddProperty("Count", PrimitiveType.Int32, getter);
        var ordinary = box.AddInstanceMethod("Ordinary", new(PrimitiveType.Int32, []));
        ordinary.LoadConstant(42); ordinary.Return();
        var overridable = box.AddVirtualMethod("Overridable", new(PrimitiveType.Int32, []));
        overridable.LoadConstant(42); overridable.Return();
        return graph.WriteExtendedCliAssembly();
    }

    private static void Check(bool condition, string message)
    {
        if (!condition) throw new Exception(message);
    }
}
