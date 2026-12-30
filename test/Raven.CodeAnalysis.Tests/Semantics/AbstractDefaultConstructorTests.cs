using System.Reflection;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class AbstractDefaultConstructorTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("abstract class Base {}", Accessibility.ProtectedAndProtected)]
    [InlineData("abstract class Base { static field value: int = 1 }", Accessibility.ProtectedAndProtected)]
    [InlineData("abstract class Base { public init() {} }", Accessibility.Public)]
    [InlineData("open class Base {}", Accessibility.Public)]
    public void DefaultConstructorRespectsOwnerAndExplicitAccess(string source, Accessibility expected)
    {
        var compilation = Create(source);
        var type = compilation.GetTypeByMetadataName("Base")!;
        var constructor = Assert.Single(type.Constructors.Where(method => !method.IsStatic));
        Assert.Equal(expected, constructor.DeclaredAccessibility);
        Assert.All(type.GetMembers(".cctor"), method => Assert.Equal(Accessibility.Private, method.DeclaredAccessibility));
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void PortablePlanRequiresProtectedConstructorSupport()
    {
        var compilation = Create("public abstract class Base {}");
        var type = compilation.GetTypeByMetadataName("Base")!;
        var constructor = Assert.Single(type.Constructors.Where(method => !method.IsStatic));
        foreach (var supported in new[] { false, true })
        {
            var capabilities = new EmissionCapabilities(
                Enum.GetValues<EmissionPrimitiveType>(), Enum.GetValues<LinearInstructionKind>(),
                Enum.GetValues<EmissionDeclarationKind>(), Enum.GetValues<Accessibility>(), Enum.GetValues<Accessibility>(),
                allowsRootClassSignatures: true, allowsLocalClassInheritance: true, allowsClassVirtualSlots: true,
                allowsProtectedConstructors: supported);
            Assert.Equal(supported, SourceCallablePlan.TryCreate(constructor, out _, capabilities));
        }
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_DerivedClassCanCallProtectedImplicitConstructor()
    {
        var compilation = Create("public abstract class Base {}\npublic class Derived : Base {}");
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        var parent = assembly.GetType("Base", throwOnError: true)!;
        var derived = assembly.GetType("Derived", throwOnError: true)!;
        Assert.True(parent.IsInstanceOfType(Activator.CreateInstance(derived)));
        var constructor = Assert.Single(parent.GetConstructors(BindingFlags.Instance | BindingFlags.Public | BindingFlags.NonPublic));
        Assert.True(constructor.IsFamily);
    }

    private static Compilation Create(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("AbstractDefault", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        return compilation;
    }
}
