using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

public sealed class ProjectEmissionOrderTests
{
    [Fact, Trait("Target", "Shared")]
    public void CompilationPreservesProjectDocumentOrder()
    {
        var workspace = new AdhocWorkspace();
        var solution = workspace.CurrentSolution;
        var project = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(project, "App");
        var paths = Enumerable.Range(0, 12).Reverse().Select(i => $"File{i}.rvn").ToArray();
        foreach (var path in paths)
            solution = solution.AddDocument(DocumentId.CreateNew(project), path, SourceText.From(""), path);

        Assert.True(workspace.TryApplyChanges(solution));
        Assert.Equal(paths, workspace.GetCompilation(project).SyntaxTrees.Select(tree => tree.FilePath));
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void SourceCoreRecordCanDeclareCopyBeforeObjectEqualityMembers()
    {
        var record = SyntaxTree.ParseText("public record struct Pair<K, V>(val Key: K, val Value: V)");
        var root = SyntaxTree.ParseText("namespace System { public class Object {} }");
        var imports = new MetadataImportOptions("Core", null, null, true).WithNativeMetadata().WithSourceCore();
        var compilation = Compilation.Create("Core", [record, root],
            options: CompilationOptions.NeoCLR.WithMetadataImportOptions(imports));
        var declaration = Assert.Single(record.GetRoot().Members.OfType<RecordDeclarationSyntax>());
        var type = Assert.IsAssignableFrom<NamedTypeSymbol>(compilation.GetSemanticModel(record).GetDeclaredSymbol(declaration));
        var copy = Assert.Single(type.InstanceConstructors, constructor => constructor.Parameters.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(constructor.Parameters[0].Type, type));
        Assert.Equal(Accessibility.Internal, copy.DeclaredAccessibility);
    }
}
