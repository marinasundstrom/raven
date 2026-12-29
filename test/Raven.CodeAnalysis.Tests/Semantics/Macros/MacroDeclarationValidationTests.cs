using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Semantics.Macros;

[Trait("Target", "Shared")]
public sealed class MacroDeclarationValidationTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MixedContextKindsReportTheFreestandingParameterRegardlessOfOrder(bool treeFirst)
    {
        const string treeContext = "tokens: Raven.CodeAnalysis.Macros.TokenTreeMacroContext";
        const string argumentType = "Raven.CodeAnalysis.Macros.FreestandingMacroContext";
        const string argumentContext = "arguments: " + argumentType;
        var parameters = treeFirst ? $"{treeContext}, {argumentContext}" : $"{argumentContext}, {treeContext}";
        var source = $"macro Mixed({parameters}) {{}}";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("MixedContexts", [tree],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromFile(typeof(IMacroDefinition).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var mismatch = Assert.Single(compilation.GetDiagnostics().Where(d => d.Id == "RAV0933"));
        var span = mismatch.Location.SourceSpan;
        Assert.Equal(argumentType, source.Substring(span.Start, span.Length));
    }
}
