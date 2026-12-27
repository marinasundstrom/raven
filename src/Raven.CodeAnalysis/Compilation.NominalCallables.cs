using System.Text;
using System.Runtime.CompilerServices;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IImportedNominalCallable { bool IsNominalCallable { get; } }

public partial class Compilation
{
    private static readonly ConditionalWeakTable<SyntaxTree, NominalCallableDeclarationSyntax> SourceCallables = new();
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
                source.AppendLine($"{visibility} struct {owner} {constraints} {{");
                source.AppendLine($"    private val callback: {shape}");
                source.AppendLine($"    init(callback: {shape}) {{ self.callback = callback }}");
                source.AppendLine($"    static func implicit(callback: {shape}) -> {owner} => {owner}(callback)");
                source.AppendLine($"    func Invoke{node.ParameterList} -> {node.ReturnType.Type} => callback({string.Join(", ", inputs.Select(p => p.Identifier.Text))})");
                source.AppendLine("}");
                var companion = SyntaxTree.ParseText(source.ToString(), path: $"{tree.FilePath}.{node.Span.Start}.callable.g.rvn");
                SourceCallables.Add(companion, node);
                trees.Add(companion);
            }
        }
        return new(trees.ToArray(), diagnostics);
    }

    internal static INamedTypeSymbol? GetNominalCallableTarget(INamedTypeSymbol type)
    {
        if (!IsNominalCallable(type))
            return null;
        return type.GetMembers("op_Implicit").OfType<IMethodSymbol>()
            .FirstOrDefault(method => method.IsStatic && method.Parameters.Length == 1)?
            .Parameters[0].Type as INamedTypeSymbol;
    }

    public static string FormatNominalCallableSignature(NominalCallableDeclarationSyntax node) =>
        $"type {node.Identifier}{node.TypeParameterList} = {node.ParameterList} -> {node.ReturnType.Type} {string.Join(" ", node.ConstraintClauses)}".TrimEnd();

    private static NominalCallableDeclarationSyntax? SourceDeclaration(INamedTypeSymbol type) =>
        type is { TypeKind: TypeKind.Struct, OriginalDefinition: { } definition } &&
        definition.DeclaringSyntaxReferences is { IsDefaultOrEmpty: false } references &&
        references[0].SyntaxTree is { } tree &&
        SourceCallables.TryGetValue(tree, out var declaration) ? declaration : null;

    internal static bool IsNominalCallable(INamedTypeSymbol type) =>
        type.OriginalDefinition is IImportedNominalCallable { IsNominalCallable: true } || SourceDeclaration(type) is not null;

    public static string? GetNominalCallableSignature(ITypeSymbol type)
    {
        if (type is not INamedTypeSymbol { OriginalDefinition: INamedTypeSymbol definition }) return null;
        if (SourceDeclaration(definition) is { } source) return FormatNominalCallableSignature(source);
        if (definition is not IImportedNominalCallable { IsNominalCallable: true }) return null;
        var invoke = definition.GetMembers("Invoke").OfType<IMethodSymbol>().Single();
        static string Display(ITypeSymbol type) =>
            System.Text.RegularExpressions.Regex.Replace(type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), @"\bvoid\b", "unit");
        var parameters = string.Join(", ", invoke.Parameters.Select(p => $"{p.Name}: {Display(p.Type)}"));
        var arguments = definition.Arity == 0 ? "" : $"<{string.Join(", ", definition.TypeParameters.Select(p => p.Name))}>";
        var constraints = string.Concat(definition.TypeParameters.Where(p => p.ConstraintTypes.Any())
            .Select(p => $" where {p.Name} : {string.Join(", ", p.ConstraintTypes.Select(Display))}"));
        return $"type {definition.Name}{arguments} = ({parameters}) -> {Display(invoke.ReturnType)}{constraints}";
    }
}
