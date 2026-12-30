using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class OperatorPairBindingTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void PartialPairsResolveAliasesInTheirOwnFiles(bool conversion, bool different)
    {
        var checkedMember = conversion
            ? "static func checked explicit(value: Box) -> int => 1"
            : "static func checked +(value: Box, n: int) -> Box => value";
        var ordinaryMember = conversion
            ? "static func explicit(value: Box) -> Number => 1"
            : "static func +(value: Box, n: Number) -> Box => value";
        var first = SyntaxTree.ParseText($$"""
            alias Number = System.{{(different ? "Int32" : "Int64")}}
            partial class Box {
                {{checkedMember}}
            }
            """, path: "checked.rvn");
        var second = SyntaxTree.ParseText($$"""
            alias Number = System.{{(different ? "Int64" : "Int32")}}
            partial class Box {
                {{ordinaryMember}}
            }
            """, path: "ordinary.rvn");
        var compilation = Compilation.Create("OperatorPairs", [first, second], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        if (different)
        {
            var diagnostic = Assert.Single(errors);
            Assert.Equal(CompilerDiagnostics.CheckedOperatorPairRequired.Id, diagnostic.Id);
            Assert.Same(first, diagnostic.Location.SourceTree);
        }
        else
        {
            Assert.Empty(errors);
        }
    }

    [Fact]
    public void TruthPairUsesTheOtherPartsAlias()
    {
        var first = SyntaxTree.ParseText("""
            partial class Box {
                static func true(value: Box) -> bool => true
            }
            """, path: "true.rvn");
        var second = SyntaxTree.ParseText("""
            alias Item = Box
            partial class Box {
                static func false(value: Item) -> bool => false
            }
            """, path: "false.rvn");
        var compilation = Compilation.Create("TruthPair", [first, second], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }
}
