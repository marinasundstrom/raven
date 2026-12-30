using System.Reflection;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class PointerComparisonContractTests
{
    private static MetadataReference[] References() => TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(p => MetadataReference.CreateFromFile(p)).ToArray();

    [Theory]
    [InlineData("==")]
    [InlineData("!=")]
    [InlineData("<")]
    [InlineData(">")]
    [InlineData("<=")]
    [InlineData(">=")]
    [Trait("Target", "DotNet")]
    public void DotNet_DifferentPointerElementsCompareAddresses(string operation)
        => VerifyBinding(operation, TargetPlatform.DotNet);

    [Theory]
    [InlineData("==")]
    [InlineData("!=")]
    [InlineData("<")]
    [InlineData(">")]
    [InlineData("<=")]
    [InlineData(">=")]
    [Trait("Target", "NeoCLR")]
    public void NeoCLR_DifferentPointerElementsCompareAddresses(string operation)
        => VerifyBinding(operation, TargetPlatform.NeoCLR);

    [Theory]
    [InlineData("==")]
    [InlineData("!=")]
    [InlineData("<")]
    [InlineData(">")]
    [InlineData("<=")]
    [InlineData(">=")]
    [Trait("Target", "Shared")]
    public void PortableAdmissionRejectsUnavailableAddressComparisons(string operation)
        => VerifyBinding(operation, TargetPlatform.DotNet, permitComparisons: false);

    [Theory]
    [InlineData("==")]
    [InlineData("!=")]
    [InlineData("<")]
    [InlineData(">")]
    [InlineData("<=")]
    [InlineData(">=")]
    [Trait("Target", "DotNet")]
    public void DotNet_VoidPointerComparesWithTypedPointer(string operation)
        => VerifyBinding(operation, TargetPlatform.DotNet, leftType: "*()");

    private static void VerifyBinding(string operation, TargetPlatform target, bool permitComparisons = true, string leftType = "*byte")
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ static unsafe func Compare(a: {leftType}, b: *int) -> bool {{ return a {operation} b }} }}");
        var compilation = Compilation.Create("PointerComparison", [tree], References(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(tree);
        var expression = tree.GetRoot().DescendantNodes().OfType<InfixOperatorExpressionSyntax>().Single();
        Assert.Equal(SpecialType.System_Boolean, model.GetTypeInfo(expression).Type!.SpecialType);
        // This checks shared binding with the selected target, not a configured native CLI emission.
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = (MethodSymbol)model.GetDeclaredSymbol(declaration)!;
        var instructions = Enum.GetValues<LinearInstructionKind>().Where(kind => permitComparisons ||
            kind is not (LinearInstructionKind.Equal or LinearInstructionKind.UnsignedLess or LinearInstructionKind.UnsignedGreater));
        var capabilities = new EmissionCapabilities(Enum.GetValues<EmissionPrimitiveType>(), instructions,
            Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(), allowsUnmanagedPointers: true);
        Assert.True(SourceCallablePlan.TryCreate(method, out var plan, capabilities));
        var admitted = plan!.TryLowerBody(compilation, _ => false, out _, out var failure, capabilities);
        Assert.Equal(permitComparisons, admitted);
        if (!permitComparisons)
            Assert.NotNull(failure);
    }

    [Theory]
    [InlineData("==")]
    [InlineData("!=")]
    [InlineData("<")]
    [InlineData(">")]
    [InlineData("<=")]
    [InlineData(">=")]
    [Trait("Target", "DotNet")]
    public void DotNet_ComparisonUsesUnsignedAddressesAtRuntime(string operation)
    {
        var tree = SyntaxTree.ParseText($"class Probe {{ static unsafe func Compare(a: *byte, b: *int) -> bool {{ return a {operation} b }} }}");
        var compilation = Compilation.Create("PointerRuntime" + Guid.NewGuid().ToString("N"), [tree], References(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        var method = assembly.GetType("Probe")!.GetMethod("Compare")!;
        // Supply raw addresses without requiring Raven numeric-to-pointer conversions.
        var adapter = new System.Reflection.Emit.DynamicMethod("CompareAddresses", typeof(bool), [typeof(nint), typeof(nint)], true);
        var il = adapter.GetILGenerator();
        il.Emit(System.Reflection.Emit.OpCodes.Ldarg_0);
        il.Emit(System.Reflection.Emit.OpCodes.Conv_U);
        il.Emit(System.Reflection.Emit.OpCodes.Ldarg_1);
        il.Emit(System.Reflection.Emit.OpCodes.Conv_U);
        il.Emit(System.Reflection.Emit.OpCodes.Call, method);
        il.Emit(System.Reflection.Emit.OpCodes.Ret);
        var compare = adapter.CreateDelegate<Func<nint, nint, bool>>();
        nint[] addresses = [0, 1, -1, nint.MinValue];
        foreach (var a in addresses)
            foreach (var b in addresses)
            {
                var x = unchecked((nuint)a);
                var y = unchecked((nuint)b);
                var expected = operation switch { "==" => x == y, "!=" => x != y, "<" => x < y, ">" => x > y, "<=" => x <= y, ">=" => x >= y, _ => throw new Exception() };
                Assert.Equal(expected, compare(a, b));
            }
    }
}
