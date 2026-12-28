using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;
using Raven.CodeAnalysis.Syntax;

var workspace = RavenWorkspace.Create(projectSystemService: new MsBuildProjectSystemService(
    RavenProjectConventions.Default, false, null, null, metadataProvider: new NeoClrProjectMetadataProvider()));
var compilation = workspace.GetCompilation(workspace.OpenProject(args.Single()));
var tree = compilation.SyntaxTrees.Single(t => Path.GetFileName(t.FilePath) == "Consumer.rvn");
var model = compilation.GetSemanticModel(tree);
var annotation = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
    .Single(id => id.Identifier.ValueText == "Percentage");
var type = model.GetTypeInfo(annotation).Type!;
var method = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>()
    .Select(call => model.GetSymbolInfo(call).Symbol).OfType<MethodSymbol>().First(m => m.Name == "Read");
if (type.ContainingAssembly.Name != "Contracts" ||
    !SymbolEqualityComparer.Default.Equals(type, method.Parameters[0].Type) ||
    Compilation.GetInt32RangeRefinement(type) != new Int32RangeRefinement(0, 100))
    throw new Exception($"Unexpected imported range on {method}: {type}");
Console.WriteLine("Semantic model: Contracts Percentage, inclusive Int32 range [0, 100].");
