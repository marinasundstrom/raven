using System;
using System.IO;
using System.Reflection;
using System.Runtime.InteropServices;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public class ExternCodeGenTests
{
    [Fact]
    public void ExternDllImportMethod_EmitsPInvokeImpl()
    {
        const string source = """
            import System.Runtime.InteropServices.*

            class Native {
                [DllImport("kernel32", EntryPoint: "GetTickCount")]
                public extern static func GetTickCount() -> uint;
            }
            """;

        using var peStream = Emit(source);
        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, TestMetadataReferences.Default);
        var nativeType = loaded.Assembly.GetType("Native", throwOnError: true)!;
        var method = nativeType.GetMethod("GetTickCount", BindingFlags.Public | BindingFlags.Static);
        Assert.NotNull(method);
        Assert.True(method!.Attributes.HasFlag(MethodAttributes.PinvokeImpl));
    }

    [Theory]
    [InlineData("", "Read", CharSet.None, CallingConvention.Winapi, true)]
    [InlineData(", PreserveSig: false", "Read", CharSet.None, CallingConvention.Winapi, false)]
    [InlineData(", EntryPoint: \"read_value\", CharSet: CharSet.Unicode, CallingConvention: CallingConvention.Cdecl", "read_value", CharSet.Unicode, CallingConvention.Cdecl, true)]
    public void DotNet_DllImportPreservesSignature(string options, string entryPoint, CharSet charSet, CallingConvention convention, bool preserveSig)
    {
        using var stream = Emit($$"""
            import System.Runtime.InteropServices.*

            class Native {
                [DllImport("example"{{options}})]
                public extern static func Read() -> int;
            }
            """);

        using var loaded = TestAssemblyLoader.LoadFromStream(stream, TestMetadataReferences.Default);
        var method = loaded.Assembly.GetType("Native", throwOnError: true)!.GetMethod("Read")!;
        var import = Assert.IsType<DllImportAttribute>(method.GetCustomAttribute<DllImportAttribute>());
        Assert.Equal("example", import.Value);
        Assert.Equal(entryPoint, import.EntryPoint);
        Assert.Equal(charSet, import.CharSet);
        Assert.Equal(convention, import.CallingConvention);
        Assert.Equal(preserveSig, import.PreserveSig);
    }

    [Fact]
    public void DotNet_ExplicitCharSetNonePreservesOtherImportFlags()
    {
        using var stream = Emit("""
            import System.Runtime.InteropServices.*

            class Native {
                [DllImport("example", EntryPoint: "read", CharSet: CharSet.None, SetLastError: true, ExactSpelling: true)]
                public extern static func Read() -> int;
            }
            """);

        using var loaded = TestAssemblyLoader.LoadFromStream(stream, TestMetadataReferences.Default);
        var method = loaded.Assembly.GetType("Native", throwOnError: true)!.GetMethod("Read")!;
        var import = Assert.IsType<DllImportAttribute>(method.GetCustomAttribute<DllImportAttribute>());
        Assert.Equal(CharSet.None, import.CharSet);
        Assert.True(import.SetLastError);
        Assert.True(import.ExactSpelling);
    }

    [Fact]
    public void DotNet_UnrelatedDllImportAttributeRemainsAnOrdinaryAttribute()
    {
        using var stream = Emit("""
            class DllImportAttribute : System.Attribute {
                init(name: string) { }
            }

            class Native {
                [DllImport("example")]
                public extern static func Read() -> int;
            }
            """);

        using var module = Mono.Cecil.ModuleDefinition.ReadModule(stream);
        var method = Assert.Single(module.GetType("Native").Methods, m => m.Name == "Read");
        Assert.False(method.IsPInvokeImpl);
        Assert.Contains(method.CustomAttributes, a => a.AttributeType.FullName == "DllImportAttribute");
    }

    private static MemoryStream Emit(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("native", [tree], new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddReferences(TestMetadataReferences.Default);

        var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        peStream.Position = 0;
        return peStream;
    }
}
