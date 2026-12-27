using System.Reflection;
using OmniSharp.Extensions.LanguageServer.Protocol.Models;
using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;
using Raven.CodeAnalysis.Syntax;

var methods = BindingFlags.NonPublic | BindingFlags.Static;
var handler = Assembly.Load("Raven.LanguageServer").GetType("Raven.LanguageServer.HoverHandler")!;
var display = handler.GetMethod("BuildDisplaySignatureForHover", methods)!;
var declaration = handler.GetMethod("TryBuildDeclarationSyntaxHover", methods)!;
var workspace = RavenWorkspace.Create(projectSystemService: new MsBuildProjectSystemService(
    RavenProjectConventions.Default, false, null, null, metadataProvider: new NeoClrProjectMetadataProvider()));
var compilation = workspace.GetCompilation(workspace.OpenProject(args.Single()));
var tree = compilation.SyntaxTrees.Single(t => Path.GetFileName(t.FilePath) == "Consumer.rvn");
var model = compilation.GetSemanticModel(tree);
var root = tree.GetRoot();

foreach (var name in new[] { "Adder", "Multiplier" })
{
    var expected = $"type {name}<T> = (left: T, right: T) -> T where T : Number";
    var source = SyntaxTree.ParseText("public " + expected);
    var hover = (Hover)declaration.Invoke(null, [source.GetText(), source.GetRoot(), "public type ".Length + 1])!;
    if (!hover.Contents.MarkupContent.Value.Contains(expected))
        throw new Exception($"Declaration hover for {name}: {hover.Contents}");

    var offset = root.ToFullString().IndexOf(name + "<int>", StringComparison.Ordinal);
    var use = (TypeSyntax)root.FindToken(offset).Parent!;
    var type = model.GetTypeInfo(use).Type!;
    var actual = (string)display.Invoke(null, [type, use, model, root, offset])!;
    if (actual != expected)
        throw new Exception($"Imported hover for {name}: {actual}");
}

var local = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().First(n => n.Identifier.ValueText == "plus");
var symbol = model.GetDeclaredSymbol(local)!;
var localHover = (string)display.Invoke(null, [symbol, local, model, root, local.Identifier.Span.Start])!;
if (!localHover.Contains("Adder<int>") || !localHover.Contains("(left: int, right: int) -> int"))
    throw new Exception($"Constructed callable hover: {localHover}");
Console.WriteLine("Declaration, imported type and local callable hover passed.");
