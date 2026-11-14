using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class ImportedPropertyAccessibilityTests
{
    [Fact]
    public void PublicPropertyRetainsPrivateGetterAndPublicSetter()
    {
        var compilation = CreateCompilation("class Consumer {}");
        var type = compilation.GetTypeByMetadataName(typeof(PEAccessibilityContractTests.Host).FullName!)!;
        var property = Assert.IsAssignableFrom<PropertySymbol>(type.GetMembers("SetterVisible").Single());
        Assert.Equal(Accessibility.Public, property.DeclaredAccessibility);
        Assert.Equal(Accessibility.Private, property.GetMethod!.DeclaredAccessibility);
        Assert.Equal(Accessibility.Public, property.SetMethod!.DeclaredAccessibility);
    }

    [Fact]
    public void ConsumerCanAssignPropertyWhoseGetterIsPrivate()
    {
        var compilation = CreateCompilation("""
            import Raven.CodeAnalysis.Tests.Symbols.*
            class Consumer {
                static func Write(host: PEAccessibilityContractTests.Host) {
                    host.SetterVisible = 42
                }
            }
            """);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    private static Compilation CreateCompilation(string source)
        => Compilation.Create("PropertyConsumer", [SyntaxTree.ParseText(source)],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(PEAccessibilityContractTests.Host).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
}
