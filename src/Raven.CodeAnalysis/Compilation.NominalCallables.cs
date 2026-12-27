using System.Text;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private sealed record CallableSources(SyntaxTree[] Trees, List<Diagnostic> Diagnostics);
    private CallableSources? _callables;
    private CallableSources CallableDeclarations => LazyInitializer.EnsureInitialized(ref _callables, ExpandNominalCallables);

    private CallableSources ExpandNominalCallables()
    {
        List<SyntaxTree> trees = [.. _authoredSyntaxTrees];
        List<Diagnostic> diagnostics = [];
        foreach (var tree in _authoredSyntaxTrees)
        {
            var root = tree.GetRoot();
            foreach (var node in root.DescendantNodes().OfType<NominalCallableDeclarationSyntax>())
            {
                if (node.ContainsDiagnostics) continue;
                if (Options.TargetPlatform != TargetPlatform.NeoCLR || node.AttributeLists.Count != 0 ||
                    node.ParameterList.Parameters.Any(p => p.TypeAnnotation is null || p.DefaultValue is not null ||
                        p.RefKindKeyword.RawKind != 0 || p.ParamsKeyword.RawKind != 0))
                {
                    diagnostics.Add(Diagnostic.Create(CompilerDiagnostics.InvalidNominalCallable, node.GetLocation()));
                    continue;
                }

                var scopes = node.Ancestors().OfType<BaseNamespaceDeclarationSyntax>().Reverse().ToArray();
                var source = new StringBuilder();
                if (scopes.Length != 0) source.AppendLine($"module {string.Join(".", scopes.Select(s => s.Name))}");
                foreach (var import in root.Imports.Concat(scopes.SelectMany(s => s.Imports))) source.AppendLine(import.ToString());
                foreach (var alias in root.Aliases.Concat(scopes.SelectMany(s => s.Aliases))) source.AppendLine(alias.ToString());
                var inputs = node.ParameterList.Parameters;
                var shape = $"({string.Join(", ", inputs.Select(p => p.TypeAnnotation!.Type))}) -> {node.ReturnType.Type}";
                var owner = $"{node.Identifier}{node.TypeParameterList}";
                var visibility = string.Join(" ", node.Modifiers.Select(t => t.Text));
                var constraints = string.Join(" ", node.ConstraintClauses);
                var signature = FormatNominalCallableSignature(node);
                source.AppendLine($"[System.Runtime.CompilerServices.NominalCallable({System.Text.Json.JsonSerializer.Serialize(signature, new System.Text.Json.JsonSerializerOptions { Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping })})]");
                source.AppendLine($"{visibility} struct {owner} {constraints} {{");
                source.AppendLine($"    private val callback: {shape}");
                source.AppendLine($"    init(callback: {shape}) {{ self.callback = callback }}");
                source.AppendLine($"    static func implicit(callback: {shape}) -> {owner} => {owner}(callback)");
                source.AppendLine($"    func Invoke{node.ParameterList} -> {node.ReturnType.Type} => callback({string.Join(", ", inputs.Select(p => p.Identifier.Text))})");
                source.AppendLine("}");
                trees.Add(SyntaxTree.ParseText(source.ToString(), path: $"{tree.FilePath}.{node.Span.Start}.callable.g.rvn"));
            }
        }
        return new(trees.ToArray(), diagnostics);
    }

    internal static INamedTypeSymbol? GetNominalCallableTarget(INamedTypeSymbol type)
    {
        if (GetNominalCallableSignature(type) is null)
            return null;
        return type.GetMembers("op_Implicit").OfType<IMethodSymbol>()
            .FirstOrDefault(method => method.IsStatic && method.Parameters.Length == 1)?
            .Parameters[0].Type as INamedTypeSymbol;
    }

    public static string FormatNominalCallableSignature(NominalCallableDeclarationSyntax node) =>
        $"type {node.Identifier}{node.TypeParameterList} = {node.ParameterList} -> {node.ReturnType.Type} {string.Join(" ", node.ConstraintClauses)}".TrimEnd();

    /// <summary>Returns the authored nominal callable signature retained by the experimental native contract.</summary>
    public static string? GetNominalCallableSignature(ITypeSymbol type) =>
        type is not INamedTypeSymbol { TypeKind: TypeKind.Struct, OriginalDefinition: { } definition } ? null :
        definition.GetAttributes().FirstOrDefault(a =>
            a.AttributeClass?.ToFullyQualifiedMetadataName() == "System.Runtime.CompilerServices.NominalCallableAttribute"
            && a.AttributeClass.ContainingAssembly?.Name == "System.Runtime")?.ConstructorArguments.FirstOrDefault().Value as string;
}
