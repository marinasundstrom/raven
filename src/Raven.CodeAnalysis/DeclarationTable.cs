using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

/// <summary>
/// Provides mapping from syntax nodes to declaration keys.
/// </summary>
internal sealed class DeclarationTable
{
    // Each map is complete before publication and never mutated by a later snapshot.
    private readonly Dictionary<SyntaxTree, Dictionary<SyntaxNodeMapKey, DeclKey>> _trees = new();

    public DeclarationTable(IEnumerable<SyntaxTree> syntaxTrees, DeclarationTable? previous = null)
    {
        foreach (var tree in syntaxTrees)
        {
            if (_trees.ContainsKey(tree))
                continue;

            if (previous is not null && previous._trees.TryGetValue(tree, out var reused))
            {
                _trees.Add(tree, reused);
                continue;
            }

            var declarations = new Dictionary<SyntaxNodeMapKey, DeclKey>();
            Build(tree.GetRoot(), null, declarations);
            _trees.Add(tree, declarations);
        }
    }

    private static void Build(SyntaxNode node, DeclKey? containing, Dictionary<SyntaxNodeMapKey, DeclKey> declarations)
    {
        var key = CreateDeclarationKey(node, containing);
        if (key is not null)
            declarations[new SyntaxNodeMapKey(node.Span, node.Kind)] = key;

        foreach (var child in node.ChildNodes())
            Build(child, key ?? containing, declarations);
    }

    public bool TryGetDeclKey(SyntaxNode node, [NotNullWhen(true)] out DeclKey? key)
    {
        if (node.SyntaxTree is { } tree && _trees.TryGetValue(tree, out var declarations))
            return declarations.TryGetValue(new SyntaxNodeMapKey(node.Span, node.Kind), out key);

        key = null;
        return false;
    }

    private static DeclKey? CreateDeclarationKey(SyntaxNode node, DeclKey? containing)
    {
        return node switch
        {
            ClassDeclarationSyntax cls => CreateType(cls.Identifier, cls.TypeParameterList),
            RecordDeclarationSyntax record => CreateType(record.Identifier, record.TypeParameterList),
            StructDeclarationSyntax st => CreateType(st.Identifier, st.TypeParameterList),
            UnionDeclarationSyntax union => CreateType(union.Identifier, union.TypeParameterList),
            ExtensionDeclarationSyntax extension => CreateType(extension.Identifier, extension.TypeParameterList),
            MethodDeclarationSyntax method => Create(SymbolKind.Method, method.Identifier, method.TypeParameterList?.Parameters.Count ?? 0),
            VariableDeclaratorSyntax
            {
                Identifier.Text: "_",
                Parent: VariableDeclarationSyntax { BindingKeyword.Kind: SyntaxKind.LetKeyword or SyntaxKind.ValKeyword }
            } => null,
            VariableDeclaratorSyntax { Parent.Parent: LocalDeclarationStatementSyntax } local => Create(SymbolKind.Local, local.Identifier, 0),
            _ => null
        };

        DeclKey CreateType(SyntaxToken name, TypeParameterListSyntax? parameters) =>
            Create(SymbolKind.Type, name, parameters?.Parameters.Count ?? 0);

        DeclKey Create(SymbolKind kind, SyntaxToken name, int arity) =>
            new(kind, name.ValueText, arity, containing, ImmutableArray.Create(node.GetLocation()));
    }

    private readonly record struct SyntaxNodeMapKey(TextSpan Span, SyntaxKind Kind);
}
