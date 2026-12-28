using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IImportedNominalCallable
{
    bool IsNominalCallable { get; }
}

internal static class NominalCallables
{
    private static readonly ConditionalWeakTable<SyntaxTree, NominalCallableDeclarationSyntax> SourceCallables = new();

    private static readonly ConditionalWeakTable<SyntaxTree, RangeRefinementDeclarationSyntax> SourceRanges = new();

    internal static bool IsCompanion(SyntaxTree tree) =>
        SourceCallables.TryGetValue(tree, out _) || SourceRanges.TryGetValue(tree, out _);

    internal static SyntaxTree[] Expand(SyntaxTree[] trees, TargetPlatform target, out ImmutableArray<Diagnostic> diagnostics)
    {
        List<SyntaxTree>? expanded = null;
        ImmutableArray<Diagnostic>.Builder? errors = null;
        foreach (var tree in trees)
        {
            // A derived compilation can receive a previous companion alongside the authored tree.
            if (IsCompanion(tree))
            {
                (expanded ??= new(trees)).Remove(tree);
                continue;
            }

            var root = tree.GetRoot();
            List<RangeRefinementDeclarationSyntax>? ranges = null;
            var declarations = Collect(root.Members, null, ref ranges);
            if (ranges is not null)
            {
                foreach (var range in ranges)
                {
                    if (Compilation.CreateRangeCompanion(tree, range, target) is not { } companion)
                    {
                        (errors ??= ImmutableArray.CreateBuilder<Diagnostic>()).Add(
                            Diagnostic.Create(Compilation.InvalidRefinement, range.GetLocation()));
                        continue;
                    }
                    SourceRanges.Add(companion, range);
                    (expanded ??= new(trees)).Add(companion);
                }
            }
            if (declarations is null)
                continue;

            foreach (var node in declarations)
            {
                if (node.ContainsDiagnostics || node.ReturnType.ArrowToken.IsMissing || node.EqualsToken.IsMissing)
                    continue;

                if (target != TargetPlatform.NeoCLR || node.AttributeLists.Count != 0 ||
                    node.ParameterList.Parameters.Any(p => p.TypeAnnotation is null || p.DefaultValue is not null ||
                        p.RefKindKeyword.RawKind != 0 || p.ParamsKeyword.RawKind != 0))
                {
                    (errors ??= ImmutableArray.CreateBuilder<Diagnostic>()).Add(
                        Diagnostic.Create(CompilerDiagnostics.InvalidNominalCallable, node.GetLocation()));
                    continue;
                }

                var companion = CreateCompanion(tree, root, node);
                SourceCallables.Add(companion, node);
                (expanded ??= new(trees)).Add(companion);
            }
        }

        diagnostics = errors?.ToImmutable() ?? [];
        return expanded?.ToArray() ?? trees;
    }

    // Only file and namespace members can declare callables. Never walk method bodies here.
    private static List<NominalCallableDeclarationSyntax>? Collect(SyntaxList<MemberDeclarationSyntax> members,
        List<NominalCallableDeclarationSyntax>? declarations, ref List<RangeRefinementDeclarationSyntax>? ranges)
    {
        foreach (var member in members)
        {
            if (member is NominalCallableDeclarationSyntax callable)
                (declarations ??= []).Add(callable);
            else if (member is RangeRefinementDeclarationSyntax range)
                (ranges ??= []).Add(range);
            else if (member is BaseNamespaceDeclarationSyntax scope)
                declarations = Collect(scope.Members, declarations, ref ranges);
        }

        return declarations;
    }

    private static SyntaxTree CreateCompanion(SyntaxTree tree, CompilationUnitSyntax root, NominalCallableDeclarationSyntax node)
    {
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
        return SyntaxTree.ParseText(source.ToString(), path: $"{tree.FilePath}.{node.Span.Start}.callable.g.rvn");
    }

    internal static NamedTypeSymbol? Target(TargetPlatform platform, NamedTypeSymbol type)
    {
        if (platform != TargetPlatform.NeoCLR || !IsNominalCallable(type))
            return null;
        return type.GetMembers("op_Implicit").OfType<MethodSymbol>()
            .FirstOrDefault(method => method.IsStatic && method.Parameters.Length == 1)?
            .Parameters[0].Type as NamedTypeSymbol;
    }

    internal static string Format(NominalCallableDeclarationSyntax node) =>
        $"type {node.Identifier}{node.TypeParameterList} = {node.ParameterList} -> {node.ReturnType.Type} {string.Join(" ", node.ConstraintClauses)}".TrimEnd();

    private static NominalCallableDeclarationSyntax? SourceDeclaration(NamedTypeSymbol type) =>
        type is { TypeKind: TypeKind.Struct, OriginalDefinition: { } definition } &&
        definition.DeclaringSyntaxReferences is { IsDefaultOrEmpty: false } references &&
        references[0].SyntaxTree is { } tree &&
        SourceCallables.TryGetValue(tree, out var declaration) ? declaration : null;

    internal static bool IsNominalCallable(NamedTypeSymbol type) =>
        type.OriginalDefinition is IImportedNominalCallable { IsNominalCallable: true } || SourceDeclaration(type) is not null;

    internal static string? Signature(TypeSymbol type)
    {
        if (type is not NamedTypeSymbol { OriginalDefinition: NamedTypeSymbol definition }) return null;
        if (SourceDeclaration(definition) is { } source) return Format(source);
        if (definition is not IImportedNominalCallable { IsNominalCallable: true }) return null;
        var invoke = definition.GetMembers("Invoke").OfType<MethodSymbol>().Single();
        static string Display(TypeSymbol type) =>
            System.Text.RegularExpressions.Regex.Replace(type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), @"\bvoid\b", "unit");
        var parameters = string.Join(", ", invoke.Parameters.Select(p => $"{p.Name}: {Display(p.Type)}"));
        var arguments = definition.Arity == 0 ? "" : $"<{string.Join(", ", definition.TypeParameters.Select(p => p.Name))}>";
        var constraints = string.Concat(definition.TypeParameters.Where(p => p.ConstraintTypes.Any())
            .Select(p => $" where {p.Name} : {string.Join(", ", p.ConstraintTypes.Select(Display))}"));
        return $"type {definition.Name}{arguments} = ({parameters}) -> {Display(invoke.ReturnType)}{constraints}";
    }
}
