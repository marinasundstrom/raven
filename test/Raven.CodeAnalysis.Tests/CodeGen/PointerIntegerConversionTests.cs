using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.CodeGen.Portable;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class PointerIntegerConversionTests
{
    public static IEnumerable<object[]> IntegerTypes() => new[] { "sbyte", "byte", "short", "ushort", "int", "uint", "long", "ulong", "nint", "nuint" }.Select(t => new object[] { t });
    private static string[] Paths() => TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0")).ToArray();

    [Theory]
    [Trait("Target", "DotNet")]
    [MemberData(nameof(IntegerTypes))]
    public void RuntimeConversionsAgreeWithCSharp(string integer)
        => VerifyRuntimeConversions(integer, isChecked: false);

    private static void VerifyRuntimeConversions(string integer, bool isChecked)
    {
        var mode = isChecked ? "checked" : "unchecked";
        var paths = Paths();
        var source = $"class Probe {{ static unsafe func ToPointer(value: {integer}) -> nint {{ return {mode}((nint)(*byte)value) }}\n static unsafe func FromPointer(value: nint) -> {integer} {{ return {mode}(({integer})(*byte)value) }} }}";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("PointerRuntime" + Guid.NewGuid().ToString("N"), [tree], paths.Select(p => MetadataReference.CreateFromFile(p)).ToArray(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var emitted = compilation.Emit(image);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        var raven = Assembly.Load(image.ToArray()).GetType("Probe")!;
        var csharpSource = $"public static unsafe class Probe {{ public static nint ToPointer({integer} value) => {mode}((nint)(byte*)value); public static {integer} FromPointer(nint value) => {mode}(({integer})(byte*)value); }}";
        var oracle = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("PointerOracle" + Guid.NewGuid().ToString("N"),
            [Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText(csharpSource)], paths.Select(p => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(p)),
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary, allowUnsafe: true));
        using var oracleImage = new MemoryStream();
        var oracleResult = oracle.Emit(oracleImage);
        Assert.True(oracleResult.Success, string.Join(Environment.NewLine, oracleResult.Diagnostics));
        var csharp = Assembly.Load(oracleImage.ToArray()).GetType("Probe")!;
        foreach (var value in Values(integer))
            Assert.Equal(Invoke(csharp.GetMethod("ToPointer")!, value), Invoke(raven.GetMethod("ToPointer")!, value));
        foreach (var address in new nint[] { 0, 1, -1, nint.MinValue, nint.MaxValue, 0x12345678 })
            Assert.Equal(Invoke(csharp.GetMethod("FromPointer")!, address), Invoke(raven.GetMethod("FromPointer")!, address));

        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), allowsUnmanagedPointers: true);
        var model = compilation.GetSemanticModel(tree);
        foreach (var declaration in tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>())
        {
            var method = (MethodSymbol)model.GetDeclaredSymbol(declaration)!;
            Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
            Assert.True(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities), failure?.Detail);
        }
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [MemberData(nameof(IntegerTypes))]
    public void IntegerPointerConversionsRemainExplicit(string integer)
    {
        var paths = Paths();
        foreach (var pair in new[] { (integer, "*byte"), ("*byte", integer) })
        {
            var tree = SyntaxTree.ParseText($"class Probe {{ static unsafe func Convert(value: {pair.Item1}) -> {pair.Item2} {{ return value }} }}");
            var compilation = Compilation.Create("ImplicitPointer", [tree], paths.Select(p => MetadataReference.CreateFromFile(p)).ToArray(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        }
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("bool")]
    [InlineData("char")]
    [InlineData("float")]
    [InlineData("double")]
    [InlineData("decimal")]
    public void NonIntegerPointerCastsRemainInvalid(string type)
    {
        var paths = Paths();
        foreach (var pair in new[] { (type, "*byte"), ("*byte", type) })
        {
            var tree = SyntaxTree.ParseText($"class Probe {{ static unsafe func Convert(value: {pair.Item1}) -> {pair.Item2} {{ return ({pair.Item2})value }} }}");
            var compilation = Compilation.Create("InvalidPointer", [tree], paths.Select(p => MetadataReference.CreateFromFile(p)).ToArray(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        }
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_ClassificationPublishesExplicitPointerConversions() => VerifyClassification(TargetPlatform.DotNet);

    [Fact]
    [Trait("Target", "NeoCLR")]
    public void NeoCLR_ClassificationPublishesExplicitPointerConversions() => VerifyClassification(TargetPlatform.NeoCLR);

    private static void VerifyClassification(TargetPlatform target)
    {
        // Controlled semantic contracts; no native CLI profile is emitted here.
        var compilation = Compilation.Create("PointerClassification", [], Paths().Select(p => MetadataReference.CreateFromFile(p)).ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var pointer = compilation.CreatePointerTypeSymbol(compilation.GetSpecialType(SpecialType.System_Byte));
        foreach (var special in new[] { SpecialType.System_SByte, SpecialType.System_Byte, SpecialType.System_Int16,
            SpecialType.System_UInt16, SpecialType.System_Int32, SpecialType.System_UInt32, SpecialType.System_Int64,
            SpecialType.System_UInt64, SpecialType.System_IntPtr, SpecialType.System_UIntPtr })
        {
            var integer = compilation.GetSpecialType(special);
            foreach (var conversion in new[] { compilation.ClassifyConversion(pointer, integer), compilation.ClassifyConversion(integer, pointer) })
            {
                Assert.True(conversion.Exists);
                Assert.True(conversion.IsPointer);
                Assert.False(conversion.IsImplicit);
                Assert.False(conversion.IsUserDefined);
            }
        }
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void PortableTargetWithoutPointerCapabilityRejectsTheBody()
    {
        var tree = SyntaxTree.ParseText("class Probe { static unsafe func Convert(value: nint) -> long { return (long)(*byte)value } }");
        var compilation = Compilation.Create("PointerDenied", [tree], Paths().Select(p => MetadataReference.CreateFromFile(p)).ToArray(), new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var method = (MethodSymbol)model.GetDeclaredSymbol(tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single())!;
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), allowsUnmanagedPointers: false);
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        Assert.False(plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities));
        Assert.NotNull(failure);
    }

    private static (object? Value, Type? Exception) Invoke(MethodInfo method, object value)
    {
        try { return (method.Invoke(null, [value]), null); }
        catch (TargetInvocationException exception) when (exception.InnerException is not null)
        { return (null, exception.InnerException.GetType()); }
    }

    private static object[] Values(string type) => type switch
    {
        "sbyte" => [(sbyte)0, (sbyte)-1, sbyte.MinValue, sbyte.MaxValue],
        "byte" => [(byte)0, (byte)1, byte.MaxValue],
        "short" => [(short)0, (short)-1, short.MinValue, short.MaxValue],
        "ushort" => [(ushort)0, (ushort)1, ushort.MaxValue],
        "int" => [0, -1, int.MinValue, int.MaxValue],
        "uint" => [0u, 1u, uint.MaxValue, 0x80000000u],
        "long" => [0L, -1L, long.MinValue, long.MaxValue],
        "ulong" => [0UL, 1UL, ulong.MaxValue, 0x8000000000000000UL],
        "nint" => [(nint)0, (nint)(-1), nint.MinValue, nint.MaxValue],
        "nuint" => [(nuint)0, (nuint)1, nuint.MaxValue],
        _ => throw new ArgumentException(type)
    };
}
