using System;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Reflection.Metadata;
using System.Reflection.PortableExecutable;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

public class CodeGeneratorTests
{
    [Fact]
    public void Emit_ShouldGenerateClass()
    {
        var code = """
class Foo {
    func Test() -> unit {
        return;
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;

        Assert.NotNull(assembly.GetType("Foo", true));
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void Emit_WithPdbFileStream_WritesPdbToProvidedPathAndUsesFileNameInCodeView()
    {
        var code = """
class Foo {
    static func Main() -> int {
        return 0;
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("MyAssembly", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        var outputDirectory = Path.Combine(Path.GetTempPath(), $"raven-pdb-{Guid.NewGuid():N}");
        Directory.CreateDirectory(outputDirectory);

        try
        {
            var assemblyPath = Path.Combine(outputDirectory, "MyAssembly.dll");
            var pdbPath = Path.Combine(outputDirectory, "custom-sýmbols.pdb");

            using (var peStream = File.Open(assemblyPath, FileMode.Create, FileAccess.Write, FileShare.None))
            using (var pdbStream = File.Open(pdbPath, FileMode.Create, FileAccess.Write, FileShare.None))
            {
                var result = compilation.Emit(peStream, pdbStream);
                Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
            }

            Assert.True(File.Exists(pdbPath));
            Assert.True(new FileInfo(pdbPath).Length > 0);

            using var peReadStream = File.OpenRead(assemblyPath);
            using var peReader = new PEReader(peReadStream, PEStreamOptions.PrefetchEntireImage);

            var codeViewEntry = peReader.ReadDebugDirectory()
                .First(entry => entry.Type == DebugDirectoryEntryType.CodeView);
            var codeViewData = peReader.ReadCodeViewDebugDirectoryData(codeViewEntry);

            Assert.Equal("custom-sýmbols.pdb", codeViewData.Path);
            using var symbols = MetadataReaderProvider.FromPortablePdbStream(File.OpenRead(pdbPath));
            var id = new BlobContentId(symbols.GetMetadataReader().DebugMetadataHeader!.Id);
            Assert.Equal(id.Guid, codeViewData.Guid);
            Assert.Equal(id.Stamp, codeViewEntry.Stamp);
        }
        finally
        {
            Directory.Delete(outputDirectory, recursive: true);
        }
    }

    [Fact]
    public void Emit_WithSelfOverrideAndIndexer_DoesNotCrashOnSequencePoint()
    {
        var code = """
namespace Samples

import System.Console.*
import System.Collections.Generic.List<>

let p = Person(42)
WriteLine(p.Name)

open class Base {
    virtual func self(str: string) -> () {
    }
}

class Person : Base {
    var age: int = 0
    var name: string
    var roles: List<string> = []

    init(age: int) {
        self.age = age
    }

    var Name: string {
        get {
            name
        }
        set {
            name = value
        }
    }

    var self[index: int]: string {
        get => roles[index]
        set => roles[index] = value
    }

    override func self(str: string) -> () {
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
    }

    [Fact]
    public void Emit_WithSingleMainInNonProgramType_UsesThatEntryPoint()
    {
        var code = """
class Helper {
    static func Main() -> int {
        return 0;
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var entryPoint = assembly.EntryPoint;

        Assert.NotNull(entryPoint);
        Assert.Equal("Helper", entryPoint!.DeclaringType!.Name);
    }

    [Fact]
    public void Emit_WithAsyncMainInClass_SynthesizesBridgeEntryPoint()
    {
        var code = """
import System.Threading.Tasks.*

class Helper {
    static async func Main(args: string[]) -> Task<int> {
        await Task.Delay(1);
        return 7;
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Seek(0, SeekOrigin.Begin);

        var resolver = new PathAssemblyResolver(references.Select(r => ((PortableExecutableReference)r).FilePath));
        using var mlc = new MetadataLoadContext(resolver);

        var assembly = mlc.LoadFromStream(peStream);
        var entryPoint = assembly.EntryPoint;

        Assert.NotNull(entryPoint);
        Assert.Equal("<Main>_EntryPoint", entryPoint!.Name);
        Assert.Equal(typeof(int).FullName, entryPoint.ReturnType.FullName);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var runtimeEntryPoint = loaded.Assembly.EntryPoint;
        Assert.NotNull(runtimeEntryPoint);
        var exitCode = runtimeEntryPoint!.Invoke(null, new object?[] { Array.Empty<string>() });

        Assert.Equal(7, exitCode);
    }

    [Fact]
    public void Emit_WithAsyncFunctionMain_SynthesizesBridgeEntryPoint()
    {
        var code = """
import System.Threading.Tasks.*

async func Main() -> Task<int> {
    await Task.Delay(1);
    return 11;
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Seek(0, SeekOrigin.Begin);

        var resolver = new PathAssemblyResolver(references.Select(r => ((PortableExecutableReference)r).FilePath));
        using var mlc = new MetadataLoadContext(resolver);

        var assembly = mlc.LoadFromStream(peStream);
        var entryPoint = assembly.EntryPoint;

        Assert.NotNull(entryPoint);
        Assert.Equal("<Main>_EntryPoint", entryPoint!.Name);
        Assert.Equal(typeof(int).FullName, entryPoint.ReturnType.FullName);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var runtimeEntryPoint = loaded.Assembly.EntryPoint;
        Assert.NotNull(runtimeEntryPoint);
        var exitCode = runtimeEntryPoint!.Invoke(null, Array.Empty<object?>());

        Assert.Equal(11, exitCode);
    }

    [Fact]
    public void Emit_WithAsyncFunctionMainReturningTask_SynthesizesBridgeEntryPoint()
    {
        var code = """
import System.Console.*
import System.Threading.Tasks.*

async func Main() -> Task {
    await Task.Delay(1);
    WriteLine("Async hello");
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Seek(0, SeekOrigin.Begin);

        var resolver = new PathAssemblyResolver(references.Select(r => ((PortableExecutableReference)r).FilePath));
        using var mlc = new MetadataLoadContext(resolver);

        var assembly = mlc.LoadFromStream(peStream);
        var entryPoint = assembly.EntryPoint;

        Assert.NotNull(entryPoint);
        Assert.Equal("<Main>_EntryPoint", entryPoint!.Name);
        Assert.Equal(typeof(void).FullName, entryPoint.ReturnType.FullName);

        using var writer = new StringWriter();
        var originalOut = Console.Out;

        try
        {
            Console.SetOut(writer);

            using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
            var runtimeEntryPoint = loaded.Assembly.EntryPoint;
            Assert.NotNull(runtimeEntryPoint);
            var exitCode = runtimeEntryPoint!.Invoke(null, Array.Empty<object?>());

            Assert.Null(exitCode);
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        var output = writer.ToString().Replace("\r\n", "\n").Trim();
        Assert.Equal("Async hello", output);
    }

    [Fact]
    public void Emit_WithMultipleValidMainMethods_FailsWithAmbiguousEntryPointDiagnostic()
    {
        var code = """
class Program {
    static func Main() -> int {
        return 42;
    }
}

class Helper {
    static func Main() -> int {
        return 0;
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.False(result.Success);
        Assert.Contains(result.Diagnostics, d => d.Descriptor == CompilerDiagnostics.EntryPointIsAmbiguous);
        Assert.DoesNotContain(result.Diagnostics, d => d.Descriptor == CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint);
    }

    [Fact]
    public void Emit_ShouldAlwaysIncludeUnitType()
    {
        var code = """
class C {
    func Do() -> unit {
        ()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
    }

    [Fact]
    public void Emit_DiscardUnitExpressionStatement_ExecutesWithoutInvalidProgram()
    {
        var code = """
import System.Console.*

WriteLine("Test")
_ = WriteLine("Test")
let _ = WriteLine("Test")
let result = WriteLine("Test")
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("discard_unit_regression", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var entryPoint = loaded.Assembly.EntryPoint;
        Assert.NotNull(entryPoint);

        using var writer = new StringWriter();
        var originalOut = Console.Out;

        try
        {
            Console.SetOut(writer);
            _ = entryPoint!.Invoke(null, new object?[] { Array.Empty<string>() });
        }
        finally
        {
            Console.SetOut(originalOut);
        }

        var output = writer.ToString()
            .Replace("\r\n", "\n", StringComparison.Ordinal)
            .Trim();
        Assert.Equal("Test\nTest\nTest\nTest", output);
    }

    [Fact]
    public void Emit_ClassImplementingInterface_RegistersInterfaceImplementation()
    {
        var code = """
interface IFoo {
}

class Foo : IFoo {
    init() {}
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Seek(0, SeekOrigin.Begin);

        using var peReader = new PEReader(peStream, PEStreamOptions.PrefetchEntireImage);
        var metadataReader = peReader.GetMetadataReader();

        var fooType = metadataReader.TypeDefinitions
            .Select(metadataReader.GetTypeDefinition)
            .First(typeDefinition =>
            {
                var name = metadataReader.GetString(typeDefinition.Name);
                if (name != "Foo")
                    return false;

                var ns = metadataReader.GetString(typeDefinition.Namespace);
                return string.IsNullOrEmpty(ns);
            });

        Assert.Contains(fooType.GetInterfaceImplementations(), handle =>
        {
            var implementation = metadataReader.GetInterfaceImplementation(handle);
            var (ns, name) = GetTypeIdentity(metadataReader, implementation.Interface);
            return name == "IFoo" && string.IsNullOrEmpty(ns);
        });
    }

    [Fact]
    public void Emit_ClassWithInterfaceMethod_EmitsInterfaceContract()
    {
        var code = """
import System.*

class Foo : IDisposable {
    init() {

    }

    func Dispose() -> unit {

    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);

        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Seek(0, SeekOrigin.Begin);

        using var peReader = new PEReader(peStream, PEStreamOptions.PrefetchEntireImage);
        var metadataReader = peReader.GetMetadataReader();

        var fooType = metadataReader.TypeDefinitions
            .Select(metadataReader.GetTypeDefinition)
            .First(typeDefinition =>
            {
                var name = metadataReader.GetString(typeDefinition.Name);
                if (name != "Foo")
                    return false;

                var ns = metadataReader.GetString(typeDefinition.Namespace);
                return string.IsNullOrEmpty(ns);
            });

        var disposeHandle = fooType.GetMethods()
            .First(methodHandle =>
            {
                var methodDefinition = metadataReader.GetMethodDefinition(methodHandle);
                return metadataReader.GetString(methodDefinition.Name) == "Dispose";
            });

        var disposeMethod = metadataReader.GetMethodDefinition(disposeHandle);
        Assert.True(disposeMethod.Attributes.HasFlag(MethodAttributes.Virtual));
        Assert.True(disposeMethod.Attributes.HasFlag(MethodAttributes.Final));

        Assert.Contains(fooType.GetInterfaceImplementations(), handle =>
        {
            var implementation = metadataReader.GetInterfaceImplementation(handle);
            var (ns, name) = GetTypeIdentity(metadataReader, implementation.Interface);
            return name == "IDisposable" && ns == "System";
        });

        Assert.Contains(fooType.GetMethodImplementations(), handle =>
        {
            var implementation = metadataReader.GetMethodImplementation(handle);

            if (!IsMethod(metadataReader, implementation.MethodBody, "Foo", "Dispose"))
                return false;

            return IsMethod(metadataReader, implementation.MethodDeclaration, "System.IDisposable", "Dispose");
        });
    }

    [Fact]
    public void Emit_ClassLibrary_UsesSystemRuntimeAssemblyReference()
    {
        var code = """
class Greeter {
    static func Message() -> string {
        return "Hello";
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Position = 0;
        using var peReader = new PEReader(peStream, PEStreamOptions.PrefetchEntireImage);
        var metadataReader = peReader.GetMetadataReader();

        var assemblyReferences = metadataReader.AssemblyReferences
            .Select(metadataReader.GetAssemblyReference)
            .Select(reference => metadataReader.GetString(reference.Name))
            .ToArray();

        Assert.Contains("System.Runtime", assemblyReferences);
        Assert.DoesNotContain("System.Private.CoreLib", assemblyReferences);
    }

    [Fact]
    public void Emit_ConsoleApplication_UsesTargetReferenceAssemblyIdentities()
    {
        var syntaxTree = SyntaxTree.ParseText("func Main() { System.Console.WriteLine(\"Hello\") }");
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);
        var consoleReference = TestMetadataReferences.Default
            .OfType<PortableExecutableReference>()
            .Single(reference => Path.GetFileName(reference.FilePath) == "System.Console.dll");
        var expectedConsoleVersion = AssemblyName.GetAssemblyName(consoleReference.FilePath!).Version;

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Position = 0;
        using var peReader = new PEReader(peStream, PEStreamOptions.PrefetchEntireImage);
        var metadataReader = peReader.GetMetadataReader();
        var assemblyReferences = metadataReader.AssemblyReferences
            .Select(metadataReader.GetAssemblyReference)
            .ToArray();
        var consoleAssemblyReference = Assert.Single(
            assemblyReferences,
            reference => metadataReader.GetString(reference.Name) == "System.Console");

        Assert.Equal(expectedConsoleVersion, consoleAssemblyReference.Version);
        Assert.DoesNotContain(
            assemblyReferences,
            reference => metadataReader.GetString(reference.Name) == "System.Private.CoreLib");
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void Emit_ForwardedFrameworkType_UsesSelectedReferenceAssemblyScope()
    {
        var syntaxTree = SyntaxTree.ParseText("""
class XmlProbe {
    static func Create() -> System.Xml.Linq.XElement {
        return System.Xml.Linq.XElement.Parse("<root />")
    }
}
""");
        var version = TargetFrameworkResolver.ResolveVersion("net10.0");
        var references = TargetFrameworkResolver.GetReferenceAssemblies(version)
            .Select(MetadataReference.CreateFromFile)
            .ToArray();
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Position = 0;
        using var peReader = new PEReader(peStream, PEStreamOptions.PrefetchEntireImage | PEStreamOptions.LeaveOpen);
        var metadataReader = peReader.GetMetadataReader();
        var xmlTypeReference = metadataReader.TypeReferences
            .Select(metadataReader.GetTypeReference)
            .Single(reference => metadataReader.GetString(reference.Name) == "XElement");
        var scope = metadataReader.GetAssemblyReference((AssemblyReferenceHandle)xmlTypeReference.ResolutionScope);
        Assert.Equal("System.Xml.XDocument", metadataReader.GetString(scope.Name));
        Assert.Equal(new Version(10, 0, 0, 0), scope.Version);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var element = Assert.IsType<System.Xml.Linq.XElement>(loaded.Assembly.GetType("XmlProbe")!
            .GetMethod("Create")!.Invoke(null, null));
        Assert.Equal("root", element.Name.LocalName);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void Emit_FrameworkCollectionType_UsesSelectedReferenceAssemblyScope()
    {
        var syntaxTree = SyntaxTree.ParseText("""
import System.Collections.Generic.List<>

class CollectionProbe {
    static func Run() -> int {
        let values = List<int>()
        values.Add(1)
        var sum = 0
        for value in values {
            sum += value
        }
        return sum
    }
}
""");
        var version = TargetFrameworkResolver.ResolveVersion("net10.0");
        var repository = new DirectoryInfo(AppContext.BaseDirectory);
        while (repository is not null && !File.Exists(Path.Combine(repository.FullName, "Raven.sln")))
            repository = repository.Parent;
        Assert.NotNull(repository);
        var configuration = typeof(CodeGeneratorTests).Assembly.GetCustomAttribute<AssemblyConfigurationAttribute>()!.Configuration;
        var references = TargetFrameworkResolver.GetReferenceAssemblies(version)
            .Select(MetadataReference.CreateFromFile)
            .Append(MetadataReference.CreateFromFile(Path.Combine(
                repository!.FullName,
                "src",
                "Raven.Core",
                "bin",
                configuration,
                "net10.0",
                "Raven.Core.dll")))
            .ToArray();
        var workspace = RavenWorkspace.Create(targetFramework: "net10.0");
        var projectId = workspace.AddProject(
            "test",
            compilationOptions: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
                .WithFrameworkProjectionMode(FrameworkProjectionMode.None),
            targetFramework: "net10.0");
        var project = workspace.CurrentSolution.GetProject(projectId)!;
        foreach (var reference in references)
            project = project.AddMetadataReference(reference);
        project = project.AddDocument("test.rvn", syntaxTree.GetText(), "/tmp/test.rvn").Project;
        project = project.AddDocument(
            "test.Prelude.g.rvn",
            RavenPrelude.CreateDefaultSourceText(),
            "/tmp/test.Prelude.g.rvn").Project;
        workspace.TryApplyChanges(project.Solution);
        var compilation = workspace.GetCompilation(projectId);
        _ = compilation.GetDiagnostics();

        using var peStream = new MemoryStream();
        using var pdbStream = new MemoryStream();
        var result = compilation.Emit(peStream, pdbStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Position = 0;
        using var peReader = new PEReader(peStream, PEStreamOptions.PrefetchEntireImage | PEStreamOptions.LeaveOpen);
        var metadataReader = peReader.GetMetadataReader();
        var listTypeReference = metadataReader.TypeReferences
            .Select(metadataReader.GetTypeReference)
            .Single(reference => metadataReader.GetString(reference.Name) == "List`1");
        var scope = metadataReader.GetAssemblyReference((AssemblyReferenceHandle)listTypeReference.ResolutionScope);

        Assert.Equal("System.Collections", metadataReader.GetString(scope.Name));
        Assert.Equal(new Version(10, 0, 0, 0), scope.Version);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        Assert.Equal(1, loaded.Assembly.GetType("CollectionProbe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact]
    public void Emit_InterfaceStaticMembers_EmitsCallableStatics()
    {
        var code = """
interface IUtility {
    public static func GetValue() -> int {
        return 42;
    }
}

class Consumer {
    public func Combine() -> int {
        return IUtility.GetValue();
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        Assert.Empty(syntaxTree.GetDiagnostics());
        var interfaceDecl = syntaxTree.GetRoot().Members.OfType<InterfaceDeclarationSyntax>().Single();
        var methodDecl = interfaceDecl.Members.OfType<MethodDeclarationSyntax>().Single();
        Assert.Contains(methodDecl.Modifiers, m => m.Kind == SyntaxKind.StaticKeyword);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;

        var interfaceType = assembly.GetType("IUtility", throwOnError: true)!;
        var staticMethod = interfaceType.GetMethod("GetValue", BindingFlags.Public | BindingFlags.Static);

        Assert.NotNull(staticMethod);
        Assert.True(staticMethod!.IsStatic);
        Assert.False(staticMethod.IsAbstract);
        var methodResult = (int)staticMethod.Invoke(null, Array.Empty<object?>())!;
        Assert.Equal(42, methodResult);

        var consumerType = assembly.GetType("Consumer", throwOnError: true)!;
        var combine = consumerType.GetMethod("Combine")!;
        var instance = Activator.CreateInstance(consumerType);
        var combined = (int)combine.Invoke(instance, Array.Empty<object?>())!;

        Assert.Equal(42, combined);
    }

    [Fact]
    public void Emit_InterfaceDefaultImplementations_EmitAndInvoke()
    {
        var code = """
interface ILogger {
    public func Log(message: string) -> string {
        return "[default]";
    }
}

class ConsoleLogger : ILogger {
    init() {}
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;

        var interfaceType = assembly.GetType("ILogger", throwOnError: true)!;
        var defaultMethod = interfaceType.GetMethod("Log", BindingFlags.Public | BindingFlags.Instance);

        Assert.NotNull(defaultMethod);
        Assert.False(defaultMethod!.IsAbstract);
        Assert.NotNull(defaultMethod.GetMethodBody());

        var loggerType = assembly.GetType("ConsoleLogger", throwOnError: true)!;
        var instance = Activator.CreateInstance(loggerType);
        var value = (string)defaultMethod.Invoke(instance, new object?[] { "ignored" })!;

        Assert.Equal("[default]", value);
    }

    [Fact]
    public void Emit_StaticInterfaceContract_EmitsAbstractMethodWithoutBody()
    {
        const string code = """
interface IFactory<TSelf, TValue> {
    static func Create(value: TValue) -> TSelf
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("static_interface_contract", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var interfaceType = loaded.Assembly.GetType("IFactory`2", throwOnError: true)!;
        var createMethod = interfaceType.GetMethod("Create", BindingFlags.Public | BindingFlags.Static);

        Assert.NotNull(createMethod);
        Assert.True(createMethod!.IsStatic);
        Assert.True(createMethod.IsAbstract);
        Assert.True(createMethod.IsVirtual);
        Assert.Null(createMethod.GetMethodBody());
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void Emit_StaticInterfaceImplementation_EmitsMethodOverrideMapping()
    {
        const string code = """
interface IFactory<TSelf, TValue> {
    static func Create(value: TValue) -> TSelf
}

class Factory<T> : IFactory<Factory<T>, T> {
    static func Create(value: T) -> Factory<T> => Factory<T>()
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("static_interface_implementation", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        peStream.Seek(0, SeekOrigin.Begin);
        using var peReader = new PEReader(peStream, PEStreamOptions.PrefetchEntireImage);
        var metadataReader = peReader.GetMetadataReader();
        var factoryType = metadataReader.TypeDefinitions
            .Select(metadataReader.GetTypeDefinition)
            .Single(type => metadataReader.GetString(type.Name) == "Factory`1");

        Assert.Contains(factoryType.GetMethodImplementations(), handle =>
        {
            var implementation = metadataReader.GetMethodImplementation(handle);
            return IsMethod(metadataReader, implementation.MethodBody, "Factory`1", "Create")
                && GetMethodName(metadataReader, implementation.MethodDeclaration) == "Create";
        });
    }

    [Fact]
    public void Emit_ExplicitInterfaceImplementation_EmitsPrivateOverride()
    {
        var code = """
interface ILogger {
    func Log(message: string) -> string
}

class QuietLogger : ILogger {
    func ILogger.Log(message: string) -> string {
        return "[quiet]"
    }

    func Log(message: string) -> string {
        return message
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;

        var interfaceType = assembly.GetType("ILogger", throwOnError: true)!;
        var loggerType = assembly.GetType("QuietLogger", throwOnError: true)!;
        var interfaceMethod = interfaceType.GetMethod("Log", BindingFlags.Public | BindingFlags.Instance)!;
        var interfaceMap = loggerType.GetInterfaceMap(interfaceType);
        var targetMethod = interfaceMap.TargetMethods[Array.IndexOf(interfaceMap.InterfaceMethods, interfaceMethod)];

        Assert.True(targetMethod.IsPrivate);
        Assert.Equal("ILogger.Log", targetMethod.Name);

        var instance = Activator.CreateInstance(loggerType)!;
        var value = (string)interfaceMethod.Invoke(instance, ["ignored"])!;

        Assert.Equal("[quiet]", value);
    }

    [Fact]
    public void Emit_ExplicitInterfacePropertyImplementation_EmitsPrivateOverride()
    {
        var code = """
interface ILogger {
    var Message: string {
        get
        set
    }
}

class QuietLogger : ILogger {
    var message: string = "[quiet]"

    var ILogger.Message: string {
        get => message
        set => message = value
    }

    var Echo: string {
        get => message
        set => message = value
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;

        var interfaceType = assembly.GetType("ILogger", throwOnError: true)!;
        var loggerType = assembly.GetType("QuietLogger", throwOnError: true)!;
        var interfaceProperty = interfaceType.GetProperty("Message", BindingFlags.Public | BindingFlags.Instance)!;
        var interfaceMap = loggerType.GetInterfaceMap(interfaceType);
        var instance = Activator.CreateInstance(loggerType)!;

        var getter = interfaceProperty.GetMethod!;
        var setter = interfaceProperty.SetMethod!;
        var targetGetter = interfaceMap.TargetMethods[Array.IndexOf(interfaceMap.InterfaceMethods, getter)];
        var targetSetter = interfaceMap.TargetMethods[Array.IndexOf(interfaceMap.InterfaceMethods, setter)];

        Assert.True(targetGetter.IsPrivate);
        Assert.True(targetSetter.IsPrivate);
        Assert.Equal("ILogger.get_Message", targetGetter.Name);
        Assert.Equal("ILogger.set_Message", targetSetter.Name);

        setter.Invoke(instance, ["updated"]);
        var value = (string)getter.Invoke(instance, Array.Empty<object>())!;

        Assert.Equal("updated", value);
    }

    [Fact]
    public void Emit_InheritedExplicitInterfacePropertyImplementation_EmitsPrivateOverride()
    {
        var code = """
interface IError {
    val Message: string
    val Cause: IError? => null
}

interface IParseError : IError {
}

class ParseIntError : IParseError {
    val Message: string => "parse failed"
    val IError.Cause: IError? => null
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;

        var interfaceType = assembly.GetType("IError", throwOnError: true)!;
        var errorType = assembly.GetType("ParseIntError", throwOnError: true)!;
        var interfaceProperty = interfaceType.GetProperty("Cause", BindingFlags.Public | BindingFlags.Instance)!;
        var interfaceMap = errorType.GetInterfaceMap(interfaceType);
        var getter = interfaceProperty.GetMethod!;
        var targetGetter = interfaceMap.TargetMethods[Array.IndexOf(interfaceMap.InterfaceMethods, getter)];

        Assert.True(targetGetter.IsPrivate);
        Assert.Equal("IError.get_Cause", targetGetter.Name);

        var instance = Activator.CreateInstance(errorType)!;
        var value = getter.Invoke(instance, Array.Empty<object>());

        Assert.Null(value);
    }

    [Fact]
    public void Emit_ShorthandInterfaceProperty_EmitsAbstractAccessors()
    {
        var syntaxTree = SyntaxTree.ParseText("""
interface IMessage {
    val Message: string
    var Code: int
}
""");
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var interfaceType = loaded.Assembly.GetType("IMessage", throwOnError: true)!;
        var message = interfaceType.GetProperty("Message", BindingFlags.Public | BindingFlags.Instance);
        var code = interfaceType.GetProperty("Code", BindingFlags.Public | BindingFlags.Instance);

        Assert.NotNull(message?.GetMethod);
        Assert.Null(message!.SetMethod);
        Assert.NotNull(code?.GetMethod);
        Assert.NotNull(code!.SetMethod);
        Assert.True(message.GetMethod!.IsAbstract);
        Assert.True(code.GetMethod!.IsAbstract);
        Assert.True(code.SetMethod!.IsAbstract);
    }

    [Fact]
    public void Emit_ConstructorWithImplicitReceivers_EmitsAndRuns()
    {
        var code = """
class Person {
    var storedName: string;

    public init(name: string) {
        storedName = name;
        let snapshot = storedName;
        Normalize();
    }

    private func Normalize() -> unit {
        if storedName == "" {
            storedName = "Unknown";
        }
    }

    public func GetName() -> string => storedName;
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var personType = assembly.GetType("Person", throwOnError: true)!;
        var ctor = personType.GetConstructor(new[] { typeof(string) })!;
        var getName = personType.GetMethod("GetName")!;
        Assert.Equal(typeof(string), getName.ReturnType);
    }

    private static bool IsMethod(MetadataReader metadataReader, EntityHandle handle, string containingTypeName, string methodName)
    {
        return handle.Kind switch
        {
            HandleKind.MethodDefinition => IsMethodDefinition(metadataReader, (MethodDefinitionHandle)handle, containingTypeName, methodName),
            HandleKind.MemberReference => IsMemberReference(metadataReader, (MemberReferenceHandle)handle, containingTypeName, methodName),
            _ => false,
        };
    }

    private static string GetMethodName(MetadataReader metadataReader, EntityHandle handle)
    {
        return handle.Kind switch
        {
            HandleKind.MethodDefinition => metadataReader.GetString(metadataReader.GetMethodDefinition((MethodDefinitionHandle)handle).Name),
            HandleKind.MemberReference => metadataReader.GetString(metadataReader.GetMemberReference((MemberReferenceHandle)handle).Name),
            _ => string.Empty,
        };
    }

    private static (string Namespace, string Name) GetTypeIdentity(MetadataReader metadataReader, EntityHandle handle)
    {
        return handle.Kind switch
        {
            HandleKind.TypeDefinition =>
                GetTypeIdentity(metadataReader, metadataReader.GetTypeDefinition((TypeDefinitionHandle)handle)),
            HandleKind.TypeReference =>
                GetTypeIdentity(metadataReader, metadataReader.GetTypeReference((TypeReferenceHandle)handle)),
            _ => (string.Empty, string.Empty)
        };
    }

    private static string BuildQualifiedName(string namespaceName, string typeName)
    {
        if (string.IsNullOrEmpty(namespaceName))
            return typeName;

        return $"{namespaceName}.{typeName}";
    }

    private static (string Namespace, string Name) GetTypeIdentity(MetadataReader metadataReader, TypeDefinition typeDefinition)
    {
        return (metadataReader.GetString(typeDefinition.Namespace), metadataReader.GetString(typeDefinition.Name));
    }

    private static (string Namespace, string Name) GetTypeIdentity(MetadataReader metadataReader, TypeReference typeReference)
    {
        return (metadataReader.GetString(typeReference.Namespace), metadataReader.GetString(typeReference.Name));
    }

    private static bool IsMethodDefinition(MetadataReader metadataReader, MethodDefinitionHandle methodHandle, string containingTypeName, string methodName)
    {
        var methodDefinition = metadataReader.GetMethodDefinition(methodHandle);
        if (metadataReader.GetString(methodDefinition.Name) != methodName)
            return false;

        var typeDefinition = metadataReader.GetTypeDefinition(methodDefinition.GetDeclaringType());
        var qualifiedName = BuildQualifiedName(metadataReader.GetString(typeDefinition.Namespace), metadataReader.GetString(typeDefinition.Name));
        return qualifiedName == containingTypeName;
    }

    private static bool IsMemberReference(MetadataReader metadataReader, MemberReferenceHandle handle, string containingTypeName, string methodName)
    {
        var memberReference = metadataReader.GetMemberReference(handle);
        if (metadataReader.GetString(memberReference.Name) != methodName)
            return false;

        var (ns, name) = GetTypeIdentity(metadataReader, memberReference.Parent);
        var qualifiedName = BuildQualifiedName(ns, name);
        return qualifiedName == containingTypeName;
    }
}
