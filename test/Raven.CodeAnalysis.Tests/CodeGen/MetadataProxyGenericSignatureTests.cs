using System.Runtime.Loader;

using Mono.Cecil;
using Mono.Cecil.Cil;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class MetadataProxyGenericSignatureTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void MixedImportedMembersPreserveOutArgumentsAndLeaveNoProxyTypes(bool useTargetMetadata)
    {
        var tree = SyntaxTree.ParseText("""
            import System.Text.*

            class Consumer {
                static func Parse() -> int {
                    let prefix = StringBuilder("4")
                    let text = StringBuilder(string.Empty)
                    text.Append(prefix.ToString())
                    text.Append("2")
                    if int.TryParse(text.ToString(), out var value) {
                        return value
                    }
                    return -1
                }
            }
            """);
        var compilation = Compilation.Create("MixedProxyConsumer", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithFrameworkProjectionMode(FrameworkProjectionMode.None));
        var targetCore = TestMetadataReferences.Default.OfType<PortableExecutableReference>()
            .Select(reference => reference.FilePath).First(path => Path.GetFileName(path) == "System.Runtime.dll");
        using var output = new MemoryStream();
        var emitted = compilation.Emit(output, pdbStream: null, emitOptions: useTargetMetadata
            ? new EmitOptions(System.Reflection.AssemblyName.GetAssemblyName(targetCore!))
            : null);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));

        var assembly = System.Reflection.Assembly.Load(output.ToArray());
        Assert.DoesNotContain(assembly.GetTypes(), type => type.Name.StartsWith("<RavenMetadata", StringComparison.Ordinal));
        Assert.Equal(42, assembly.GetType("Consumer")!.GetMethod("Parse")!.Invoke(null, null));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ImportedGenericMethodPreservesDistinctTypeAndMethodSlots(bool useTargetMetadata)
    {
        var fixtureName = "GenericProxyFixture" + Guid.NewGuid().ToString("N");
        using var library = AssemblyDefinition.CreateAssembly(
            new AssemblyNameDefinition(fixtureName, new Version(1, 0)),
            fixtureName, ModuleKind.Dll);
        var module = library.MainModule;
        var owner = new TypeDefinition("Fixture", "Box`1",
            TypeAttributes.Public | TypeAttributes.Abstract | TypeAttributes.Sealed, module.TypeSystem.Object);
        module.Types.Add(owner);
        var element = new GenericParameter("Element", owner);
        owner.GenericParameters.Add(element);
        // A name-and-arity fallback would pick this overload on the open owner.
        var decoy = new MethodDefinition("Select", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Void);
        owner.Methods.Add(decoy);
        var other = new GenericParameter("Result", decoy);
        decoy.GenericParameters.Add(other);
        decoy.ReturnType = other;
        decoy.Parameters.Add(new ParameterDefinition("ignored", ParameterAttributes.None, module.TypeSystem.String));
        decoy.Parameters.Add(new ParameterDefinition("value", ParameterAttributes.None, other));
        decoy.Body.Instructions.Add(Instruction.Create(OpCodes.Ldnull));
        decoy.Body.Instructions.Add(Instruction.Create(OpCodes.Throw));

        var select = new MethodDefinition("Select", MethodAttributes.Public | MethodAttributes.Static, module.TypeSystem.Void);
        owner.Methods.Add(select);
        var result = new GenericParameter("Result", select);
        select.GenericParameters.Add(result);
        select.ReturnType = result;
        select.Parameters.Add(new ParameterDefinition("ignored", ParameterAttributes.None, element));
        select.Parameters.Add(new ParameterDefinition("value", ParameterAttributes.None, result));
        select.Body.Instructions.Add(Instruction.Create(OpCodes.Ldarg_1));
        select.Body.Instructions.Add(Instruction.Create(OpCodes.Ret));
        var echo = new MethodDefinition("Echo", MethodAttributes.Public | MethodAttributes.Static, element);
        echo.Parameters.Add(new ParameterDefinition("value", ParameterAttributes.None, element));
        echo.Body.Instructions.Add(Instruction.Create(OpCodes.Ldarg_0));
        echo.Body.Instructions.Add(Instruction.Create(OpCodes.Ret));
        owner.Methods.Add(echo);
        using var referenceImage = new MemoryStream();
        library.Write(referenceImage);

        var tree = SyntaxTree.ParseText("""
            import Fixture.*

            class Forward {
                static func Map<First, Second>(first: First, second: Second) -> Second {
                    return Box<First>.Select<Second>(first, second)
                }

                static func Swap<First, Second>(first: First, second: Second) -> First {
                    return Box<Second>.Select<First>(second, first)
                }

                static func Echo<Value>(value: Value) -> Value {
                    return Box<Value>.Echo(value)
                }
            }
            """);
        var compilation = Compilation.Create("GenericProxyConsumer", [tree],
            TestMetadataReferences.Default.Append(MetadataReference.CreateFromImage(referenceImage.ToArray())).ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        using var output = new MemoryStream();
        var targetCore = TestMetadataReferences.Default.OfType<PortableExecutableReference>()
            .Select(reference => reference.FilePath).First(path => Path.GetFileName(path) == "System.Runtime.dll");
        var emitted = compilation.Emit(output, pdbStream: null, emitOptions: useTargetMetadata
            ? new EmitOptions(System.Reflection.AssemblyName.GetAssemblyName(targetCore!))
            : null);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        var loadContext = new FixtureLoadContext(fixtureName, referenceImage.ToArray());
        try
        {
            output.Position = 0;
            var runtimeAssembly = loadContext.LoadFromStream(output);
            var forward = runtimeAssembly.GetType("Forward")!;
            Assert.Equal("second", forward.GetMethod("Map")!.MakeGenericMethod(typeof(int), typeof(string)).Invoke(null, [1, "second"]));
            Assert.Equal(1, forward.GetMethod("Swap")!.MakeGenericMethod(typeof(int), typeof(string)).Invoke(null, [1, "second"]));
            Assert.Equal(42, forward.GetMethod("Echo")!.MakeGenericMethod(typeof(int)).Invoke(null, [42]));
        }
        finally
        {
            loadContext.Unload();
        }
        output.Position = 0;
        using var image = AssemblyDefinition.ReadAssembly(output);
        var references = image.MainModule.GetMemberReferences().OfType<MethodReference>()
            .Where(method => method.Name == "Select").ToArray();
        Assert.Equal(2, references.Length);
        var ownerSlots = new HashSet<int>();
        foreach (var reference in references)
        {
            var constructedOwner = Assert.IsType<GenericInstanceType>(reference.DeclaringType);
            Assert.Equal("Fixture.Box`1", constructedOwner.ElementType.FullName);
            var ownerArgument = Assert.IsType<GenericParameter>(Assert.Single(constructedOwner.GenericArguments));
            Assert.Equal(GenericParameterType.Method, ownerArgument.Type);
            ownerSlots.Add(ownerArgument.Position);
            Assert.Equal(2, reference.Parameters.Count);
            var typeSlot = Assert.IsType<GenericParameter>(reference.Parameters[0].ParameterType);
            Assert.Equal(GenericParameterType.Type, typeSlot.Type);
            Assert.Equal(0, typeSlot.Position);
            var methodSlot = Assert.IsType<GenericParameter>(reference.Parameters[1].ParameterType);
            Assert.Equal(GenericParameterType.Method, methodSlot.Type);
            Assert.Equal(0, methodSlot.Position);
            var returnSlot = Assert.IsType<GenericParameter>(reference.ReturnType);
            Assert.Equal(GenericParameterType.Method, returnSlot.Type);
            Assert.Equal(0, returnSlot.Position);
        }
        Assert.True(ownerSlots.SetEquals([0, 1]));
    }

    private sealed class FixtureLoadContext : AssemblyLoadContext
    {
        private readonly string _fixtureName;
        private readonly System.Reflection.Assembly _fixture;

        public FixtureLoadContext(string fixtureName, byte[] image) : base(isCollectible: true)
        {
            _fixtureName = fixtureName;
            using var stream = new MemoryStream(image);
            _fixture = LoadFromStream(stream);
        }

        protected override System.Reflection.Assembly? Load(System.Reflection.AssemblyName assemblyName)
            => assemblyName.Name == _fixtureName ? _fixture : null;
    }
}
