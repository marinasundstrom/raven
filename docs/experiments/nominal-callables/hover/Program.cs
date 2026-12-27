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
var compilation = workspace.GetCompilation(workspace.OpenProject(args[0]));
var tree = compilation.SyntaxTrees.Single(t => Path.GetFileName(t.FilePath) == "Consumer.rvn");
var model = compilation.GetSemanticModel(tree);
var root = tree.GetRoot();

var request = args.Length == 2 && args[1] == "--request";
var names = request ? new[] { "RequestDelegate" } : new[] { "Adder", "Multiplier" };
foreach (var name in names)
{
    var expected = request ? "type RequestDelegate = (context: HttpContext) -> Task<Result<unit, WebError>>" : $"type {name}<T> = (left: T, right: T) -> T where T : Number";
    var source = SyntaxTree.ParseText("public " + expected);
    var hover = (Hover)declaration.Invoke(null, [source.GetText(), source.GetRoot(), "public type ".Length + 1])!;
    if (!hover.Contents.MarkupContent.Value.Contains(expected))
        throw new Exception($"Declaration hover for {name}: {hover.Contents}");

    var offset = root.ToFullString().IndexOf(request ? name : name + "<int>", StringComparison.Ordinal);
    var use = (TypeSyntax)root.FindToken(offset).Parent!;
    var type = model.GetTypeInfo(use).Type!;
    var actual = (string)display.Invoke(null, [type, use, model, root, offset])!;
    if (actual != expected)
        throw new Exception($"Imported hover for {name}: {actual}");
}

var local = root.DescendantNodes().OfType<VariableDeclaratorSyntax>().First(n => n.Identifier.ValueText == (request ? "handler" : "plus"));
var symbol = model.GetDeclaredSymbol(local)!;
var localHover = (string)display.Invoke(null, [symbol, local, model, root, local.Identifier.Span.Start])!;
var localType = request ? "RequestDelegate" : "Adder<int>";
var invocation = request ? "(context: HttpContext) -> Task<Result<unit, WebError>>" : "(left: int, right: int) -> int";
if (!localHover.Contains(localType) || !localHover.Contains(invocation))
    throw new Exception($"Constructed callable hover: {localHover}");
Console.WriteLine("Declaration, imported type and local callable hover passed.");
