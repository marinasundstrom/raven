using System.Linq;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

[Trait("Target", "Shared")]
public sealed class ObsoleteIdentityTests : CompilationTestBase
{
    [Theory]
    [InlineData("ObsoleteAttribute")]
    [InlineData("Obsolete")]
    public void UnrelatedAttributeDoesNotMarkMethodObsolete(string name)
    {
        var source = $$"""
            namespace Custom {
                class {{name}} : System.Attribute { }
            }

            class Api {
                [Custom.Obsolete]
                static func Read() -> int => 42
            }

            let read: () -> int = Api.Read
            System.Console.WriteLine(Api.Read() + read())
            """;

        var (compilation, _) = CreateCompilation(source);
        Assert.DoesNotContain(compilation.GetDiagnostics().AsEnumerable(),
            d => d.Severity == DiagnosticSeverity.Error || d.Id == "RAV0505");
    }

    [Fact]
    public void UnrelatedAttributeDoesNotHidePlatformError()
    {
        const string source = """
            namespace Custom {
                class ObsoleteAttribute : System.Attribute { }
            }

            class Api {
                [Custom.Obsolete]
                [System.Obsolete("Use Next", true)]
                static func Read() -> int => 42
            }

            System.Console.WriteLine(Api.Read())
            """;

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics().AsEnumerable()
            .Where(d => d.Id == "RAV0505" || d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0505", diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Error, diagnostic.Severity);
        Assert.Contains("Use Next", diagnostic.GetMessage());
    }
}
