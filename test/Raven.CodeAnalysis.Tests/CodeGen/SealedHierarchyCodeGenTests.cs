using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public class SealedHierarchyCodeGenTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet10_ClosedClassIgnoresInternalMarkerInUnrelatedReference()
    {
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net10.0"))
            .Where(File.Exists)
            .Select(MetadataReference.CreateFromFile).ToArray();
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var shim = Compilation.Create("CompilerShim", [SyntaxTree.ParseText("""
            namespace System.Runtime.CompilerServices

            internal class IsClosedTypeAttribute : System.Attribute {}
            """)], references, options);
        using var shimImage = new MemoryStream();
        var shimResult = shim.Emit(shimImage);
        Assert.True(shimResult.Success, string.Join(Environment.NewLine, shimResult.Diagnostics));

        var tree = SyntaxTree.ParseText("""
            public sealed class Root {}
            public class Leaf : Root {}
            """);
        var compilation = Compilation.Create("Consumer", [tree],
            [.. references, MetadataReference.CreateFromImage(shimImage.ToArray())], options);
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(output, references);
        Assert.DoesNotContain(loaded.Assembly.GetReferencedAssemblies(), reference => reference.Name == "CompilerShim");
        var root = loaded.Assembly.GetType("Root", throwOnError: true)!;
        var marker = Assert.Single(root.GetCustomAttributesData(), attribute =>
            attribute.AttributeType.Name == "ClosedHierarchyAttribute");
        Assert.Same(loaded.Assembly, marker.AttributeType.Assembly);
        Assert.True(marker.AttributeType.IsNotPublic);
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_ClosedClassesAndInterfacesKeepDistinctPermittedTypesInOneAssembly()
    {
        var tree = SyntaxTree.ParseText("""
            public sealed record First<T>() {
                public record Number(Value: int) : First<int>
            }
            public sealed interface Middle<T> {
                public record Text(Value: string) : Middle<string>
            }
            public sealed record Last<T>() {
                public record Flag(Value: bool) : Last<bool>
            }
            """);
        var references = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
            .Where(File.Exists)
            .Select(path => MetadataReference.CreateFromFile(path))
            .ToArray();
        var compilation = Compilation.Create("MixedHierarchies", [tree], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, references);

        Check("First", typeof(int), "IsClosedTypeAttribute");
        Check("Middle", typeof(string), "ClosedHierarchyAttribute");
        Check("Last", typeof(bool), "IsClosedTypeAttribute");

        void Check(string name, Type argument, string expectedMarker)
        {
            var root = loaded.Assembly.GetType(name + "`1", throwOnError: true)!;
            var marker = Assert.Single(root.GetCustomAttributesData(),
                a => a.AttributeType.Name is "IsClosedTypeAttribute" or "ClosedHierarchyAttribute");
            Assert.Equal(expectedMarker, marker.AttributeType.Name);
            var permitted = root.IsInterface
                ? Assert.Single(marker.ConstructorArguments)
                : Assert.Single(marker.NamedArguments).TypedValue;
            var cases = Assert.IsAssignableFrom<IEnumerable<CustomAttributeTypedArgument>>(permitted.Value);
            var subtype = Assert.IsAssignableFrom<Type>(Assert.Single(cases).Value);
            Assert.True(root.MakeGenericType(argument).IsAssignableFrom(subtype));
        }
    }

    [Theory]
    [InlineData("net10.0", "interface")]
    [InlineData("net11.0", "interface")]
    [InlineData("net10.0", "record")]
    [InlineData("net11.0", "record")]
    public void GenericSealedHierarchy_NestedCases_PublishLoadableMetadataAndExecute(string targetFramework, string rootKind)
    {
        var code = $$"""
import System.*
import System.Console.*

sealed {{rootKind}} Expr<T>{{(rootKind == "record" ? "()" : "")}} {
    record NumericalExpr(Value: float) : Expr<float>
    record StringExpr(Value: string) : Expr<string>
    record AddExpr(Left: Expr<float>, Right: Expr<float>) : Expr<float>
}

class Program {
    public static func Run() -> string {
        let left = Expr.NumericalExpr(40)
        let right = Expr.NumericalExpr(2)
        let result = Expr.AddExpr(left, right)
        return result.ToString()
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TargetFrameworkResolver.GetReferenceAssemblies(
                TargetFrameworkResolver.ResolveVersion(targetFramework))
            .Where(File.Exists)
            .Select(MetadataReference.CreateFromFile).ToArray();

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var emitResult = compilation.Emit(peStream);
        Assert.True(emitResult.Success, string.Join(Environment.NewLine, emitResult.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var root = assembly.GetType("Expr`1", throwOnError: true)!;
        var usesNativeContract = targetFramework == "net11.0" && rootKind == "record";
        var expectedAttribute = usesNativeContract ? "IsClosedTypeAttribute" : "ClosedHierarchyAttribute";
        var attribute = Assert.Single(root.GetCustomAttributesData(), attribute =>
            attribute.AttributeType.FullName == "System.Runtime.CompilerServices." + expectedAttribute);
        var permittedArgument = usesNativeContract
            ? Assert.Single(attribute.NamedArguments).TypedValue
            : Assert.Single(attribute.ConstructorArguments);
        var permitted = Assert.IsAssignableFrom<System.Collections.Generic.IReadOnlyCollection<CustomAttributeTypedArgument>>(
            permittedArgument.Value);
        var permittedTypes = permitted.Select(argument => Assert.IsAssignableFrom<Type>(argument.Value)).ToArray();
        Assert.Equal(3, permittedTypes.Length);
        Assert.All(permittedTypes, type =>
        {
            var bases = rootKind == "interface" ? type.GetInterfaces() : new[] { type.BaseType! };
            Assert.Contains(bases, implemented =>
                implemented.IsGenericType && implemented.GetGenericTypeDefinition() == root);
        });

        var programType = assembly.GetType("Program", throwOnError: true)!;
        var run = programType.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;

        var value = (string)run.Invoke(null, Array.Empty<object>())!;
        Assert.Contains("AddExpr", value, StringComparison.Ordinal);
    }
}
